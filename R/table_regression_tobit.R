#' Tobit and sample-selection models in table_regression()
#'
#' @description
#' [table_regression()] reads the censored regressions of `AER::tobit()`
#' and the sample-selection models of `sampleSelection::selection()`,
#' `heckit()` and `treatReg()`. A tobit has one row per coefficient. A
#' selection model shows its two equations as column groups, `Outcome` then
#' `Selection`, and the parameters of its errors in an `Error terms` block.
#' The `tobit()` family of `VGAM::vglm()` is on [table_regression_vglm].
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Tobit, selection")`
#'
#' The other arguments are documented in [table_regression()]; the values
#' they take for these models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`show_components`}{`FALSE` omits the `Error terms` block of a
#'     selection model.}
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Tobit, selection", "vcov")`
#'     The variances of a `tobit` are those of a `survreg`. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Tobit, selection", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Tobit, selection", "df")`
#'     The error terms of a selection model keep their own test.}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Tobit, selection", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Tobit, selection", "exponentiate")`}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Tobit, selection", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Tobit, selection", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Tobit, selection", "nested")`
#'     The test is the likelihood-ratio test, or a Wald test for `tobit`
#'     under a robust `vcov`.}
#'   \item{`keep`, `drop`}{The error terms are matched by their names in
#'     `coef()`: `"sigma"`, `"rho"`, `"invMillsRatio"`. In column groups the
#'     terms are matched without a prefix (`"educ"`), in rows with it
#'     (`"outcome: educ"`).}
#'   \item{`outcome_labels`}{For a single selection model, the labels of
#'     its two equation groups, in their order (outcome, selection). Beside
#'     a model of another class, a selection model gives its label to its
#'     outcome group; its selection group shows the selection variable,
#'     named as any outcome by `labels`.}
#'   \item{`model_labels`}{Refused for a single selection model: its
#'     column groups are equations, relabeled by `outcome_labels`.}
#'   \item{`labels`}{A selection model is keyed on the term labels of its
#'     two equations (`"city"` for the header of a factor) and on its
#'     coefficient names (`"cityyes"`). Its interactions keep their
#'     coefficient names.}
#' }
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
#' computed on the latent (uncensored) outcome, and the note says so: on its
#' mean, the linear predictor, for the gaussian, logistic and t distributions,
#' and on its median for the others (`dist = "weibull"`, `"lognormal"`), as
#' for a `survreg()` fit ([table_regression_survival]).
#'
#' `"partial_chi2"` gives the likelihood-ratio chi-square of each of its
#' terms, on request.
#'
#' **A single selection model.** Its two equations are column groups,
#' `Outcome` then `Selection`, in the language of the table. A factor or a
#' logical predictor has a header, its levels and a reference row. The
#' `Error terms` block follows, then n and AIC, under the first group.
#'
#' **The AME of a selection model.** Each equation has the AME of its own
#' quantity, and the note says which. That of the selection equation is on
#' the probability of being observed, averaged over the rows of the fit.
#' That of the outcome equation is on the expected outcome in the whole
#' population, observed or not: the linear predictor, or for a binary
#' outcome its probability, `pnorm()` of the linear predictor. For a
#' continuous outcome, the AME of a variable that enters linearly is its
#' coefficient. The average is over the rows of the fit whose outcome
#' regressors are known, as a row not selected may lack them. A fit given
#' `start` does not keep the outcome regressors of the rows not selected:
#' they are read in the data as they stand when the table is built, so build
#' it before you change them. A variable in both equations has two AME. The
#' effects on the outcome of the observed cases, which combine the two
#' equations, are not shown, and the error terms have no AME.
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
#' **What a selection fit leaves out or holds.** `selection()`, `heckit()`
#' and `treatReg()` do not apply an `offset()` of a formula, and a warning
#' says so. A coefficient held by `fixed` has no standard error and no test.
#' The AME of its variable has both in the selection equation, and for a
#' binary outcome in the two equations: a probability also depends on the
#' coefficients estimated beside it.
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' **`AER::tobit`.** A `tobit` fit is a `survreg` model, and takes the
#' same estimators: `"CR0"`, the robust variance of [survival::survreg()]
#' with `cluster =`, and `"CR1"`, which scales it by
#' \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. Under both, a nested
#' hierarchy is tested by the Wald chi-square of the added coefficients on
#' the robust matrix. The tests are z.
#'
#' **Selection models.** Tests and intervals use the t distribution with
#' the residual df that `summary()` uses. The standard errors do not depend
#' on the units of the predictors; those of `summary()` can be infinite for
#' a predictor that takes large values, such as an income in francs or a
#' calendar year. The note names the standard errors, "classical (Fisher
#' information)" for a maximum-likelihood fit and "classical (two-step)"
#' for a two-step fit, and the number of cases with an observed outcome.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' `tobit` defaults to `r spicy:::.render_fit_stats_default("tobit")`, with
#' the scale `"sigma"` after `n` for a Gaussian fit, and `selection` to
#' `r spicy:::.render_fit_stats_default("selection")`. A two-step fit has no
#' likelihood and shows n alone.
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item For `tobit`: `HC*` and the `CR*` tokens other than `"CR0"` and
#'     `"CR1"`.
#'   \item For `tobit`: the RMST and risk-difference columns of `survreg`. A
#'     tobit models a censored response, not a time to event.
#'   \item For a selection model: every `vcov` other than `"classical"`.
#'   \item The AME columns for a `treatReg()` fit, and for a selection model
#'     whose outcome is observed in intervals (`boundaries`).
#'   \item `nested = TRUE` for a two-step fit, which has no likelihood, and
#'     for a selection model with a model of another class.
#'   \item A tobit-5 (switching regression) fit.
#'   \item A two-step fit with instruments (`inst`): its standard errors are
#'     computed on the regressors and not on their fitted values from the
#'     instruments, and are too small. Bootstrap both steps.
#'   \item A selection model fitted by maximum likelihood to a factor whose
#'     levels are not 0 and 1: the likelihood leaves out the other levels.
#'     Fit a logical outcome. A two-step fit of such a factor is a linear
#'     model of the numbers its labels hold, and warns.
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
