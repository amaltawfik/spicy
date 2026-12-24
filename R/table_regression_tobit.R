#' Tobit and sample-selection models in table_regression()
#'
#' @description
#' [table_regression()] reads the censored regressions of `AER::tobit()`
#' and the sample-selection models of `sampleSelection::selection()`,
#' `heckit()` and `treatReg()`. A tobit has one row per coefficient. A
#' selection model shows its two equations as column groups, `Outcome` then
#' `Selection`, and the parameters of its errors in an `Error terms` block.
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Tobit, selection", c("vcov", "cluster", "outcome_labels"))`
#'
#' The other arguments are documented in [table_regression()]; the values
#' they take for these models are listed below.
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Tobit, selection")`
#'
#' AME: whether the average-marginal-effects columns are available, and
#' what they estimate. Exponentiate: what `exponentiate = TRUE` gives.
#' Blocks: the labeled blocks of rows the class adds below its
#' coefficients. vcov: the values of `vcov` the class accepts. The same
#' rows are returned by
#' `subset(table_regression_models(), family == "Tobit, selection")`.
#'
#' @section What the table shows:
#' **A `tobit` model.** One row per coefficient, with the standard errors
#' of the `vcov` requested. The note names the estimator. The AME is
#' computed on the latent (uncensored) outcome, whose mean is the linear
#' predictor, and the note says so.
#'
#' `"partial_chi2"` gives the likelihood-ratio chi-square of each of its
#' terms, on request.
#'
#' **A single selection model.** Its two equations are column groups,
#' `Outcome` then `Selection`, in the language of the table. A factor or a
#' logical predictor has a header, its levels and a reference row. The
#' `Error terms` block follows, then n and AIC, under the first group.
#'
#' **A selection model beside a model of another class.** It keeps its two
#' groups, headed `<model>: Outcome` and `<model>: Selection`
#' (`Heckman: Outcome`), and its rows align by term with the other models
#' (an `lm()` and the outcome equation share the row of `educ`). Its
#' `Error terms`, n and AIC sit under its first group.
#'
#' **A table of selection models only, or `nested = TRUE`.** Each variable
#' has its `selection` and `outcome` rows.
#'
#' **Error terms.** \eqn{\sigma}{sigma} and \eqn{\rho}{rho} for a
#' maximum-likelihood fit (\eqn{\rho}{rho} alone for a binary outcome), the
#' inverse Mills ratio \eqn{\lambda}{lambda} followed by
#' \eqn{\sigma}{sigma} and \eqn{\rho}{rho} without standard errors for a
#' two-step fit.
#'
#' **Fit statistics.** See *Fit statistics* below.
#'
#' @section Values of the shared arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`tobit`: `"classical"` and `"CR1"`, as for
#'     `survreg`. `selection`: `"classical"` only, the variance of the fit.
#'     See *Standard errors, degrees of freedom and intervals*.}
#'   \item{`df`}{`Inf` or a number for both classes; `"clusters"` for
#'     `tobit` under `"CR1"`; `"residual"` for `selection`. The error terms
#'     of a selection model keep their own test.}
#'   \item{`show_components`}{`FALSE` omits the `Error terms` block of a
#'     selection model.}
#'   \item{`keep`, `drop`}{The error terms are matched by their names in
#'     `coef()`: `"sigma"`, `"rho"`, `"invMillsRatio"`. In column groups the
#'     terms are matched without a prefix (`"educ"`), in rows with it
#'     (`"outcome: educ"`).}
#'   \item{`outcome_labels`}{For a single selection model, the labels of its
#'     two equation groups, in their order (outcome, selection). Beside a
#'     model of another class, a selection model gives its label to its
#'     outcome group; its selection group shows the selection variable,
#'     named as any outcome by `labels`.}
#'   \item{`model_labels`}{Refused for a single selection model: its column
#'     groups are equations, relabeled by `outcome_labels`.}
#'   \item{`labels`}{A selection model is keyed on the term labels of its
#'     two equations (`"city"` for the header of a factor) and on its
#'     coefficient names (`"cityyes"`). Its interactions keep their
#'     coefficient names.}
#'   \item{`exponentiate`}{No effect, with a warning.}
#'   \item{`nested`}{`TRUE` compares nested `tobit` fits, or nested
#'     selection fits estimated by maximum likelihood, by likelihood-ratio
#'     test.}
#'   \item{`ci_method`}{`"wald"` only.}
#' }
#'
#' @section Standard errors, degrees of freedom and intervals:
#' **`AER::tobit`.** A `tobit` fit is a `survreg` model, and takes the
#' same estimator: `"CR1"` from [sandwich::vcovCL()], the CR0 sandwich
#' scaled by \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. Under
#' `"CR1"`, a nested hierarchy is tested by the Wald chi-square of the
#' added coefficients on the robust matrix. The tests are z.
#'
#' **Selection models.** Tests and intervals use the t distribution with
#' the residual df that `summary()` uses. The note names the standard
#' errors, "classical (Fisher information)" for a maximum-likelihood fit
#' and "classical (two-step)" for a two-step fit, and the number of cases
#' with an observed outcome.
#'
#' @section Fit statistics:
#' `tobit` defaults to `r spicy:::.render_fit_stats_default("tobit")`, with
#' the scale `"sigma"` after `n` for a Gaussian fit, and `selection` to
#' `r spicy:::.render_fit_stats_default("selection")`. A two-step fit has no
#' likelihood and shows n alone.
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item For `tobit`: `HC*` and the `CR*` tokens other than `"CR1"`.
#'   \item For `tobit`: the RMST and risk-difference columns of `survreg`. A
#'     tobit models a censored response, not a time to event.
#'   \item For a selection model: every `vcov` other than `"classical"`,
#'     and the AME columns.
#'   \item `nested = TRUE` for a two-step fit, which has no likelihood, and
#'     for a selection model with a model of another class.
#'   \item A tobit-5 (switching regression) fit.
#'   \item `standardized`, `"partial_f"`, and for a selection model
#'     `"partial_chi2"`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_survival] for `survreg`; the
#'   [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html)
#'   and
#'   [Additive, beta and selection regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-additive.html)
#'   articles.
#'
#' @name table_regression_tobit
NULL
