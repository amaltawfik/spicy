#' Multinomial models in table_regression()
#'
#' @description
#' [table_regression()] reads the baseline-category logit models of
#' `nnet::multinom()` and `mclogit::mblogit()` and the discrete-choice
#' models of `mlogit::mlogit()`. An `mblogit` fit without random effects is
#' the model of `multinom()`, and its table has the same layout. A single
#' `multinom` or `mblogit` fit sets predictors as rows and one column group
#' per non-reference outcome category, so the effect of a predictor can be
#' compared across equations along its row. An `mlogit` fit renders
#' per-alternative rows in two segments: the coefficients shared by all the
#' alternatives, then one section per non-reference alternative. Under
#' `exponentiate = TRUE` the three classes give odds ratios against the
#' reference outcome or alternative. The `multinomial()` family of
#' `VGAM::vglm()` has the table of `multinom()`; its rules are on
#' [table_regression_vglm].
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Multinomial")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for
#' multinomial models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Multinomial", "vcov")`
#'     `cluster` has one entry per observation for `multinom` and one per
#'     choice situation for `mlogit`. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Multinomial", "ci_method")`}
#'   \item{`df`}{`r spicy:::.render_family_arg("Multinomial", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Multinomial", "standardized")`}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Multinomial", "exponentiate")`
#'     These are the odds ratios of each outcome against the reference
#'     outcome: the baseline-category logits are log-odds (Agresti 2002; SAS
#'     prints "Odds Ratio Estimates" under its generalized-logit link;
#'     Stata's `mlogit, rrr` labels the same quantity a relative-risk
#'     ratio).}
#'   \item{`show_columns`}{`r spicy:::.arg_anchor("show_columns")`
#'     `r spicy:::.render_family_arg("Multinomial", "show_columns")`
#'     The AME tokens give one effect per outcome category, or per
#'     alternative (see
#'     `r spicy:::.sec_link("Average marginal effects of an mlogit model")`).}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Multinomial", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Multinomial", "nested")`
#'     The test is the likelihood-ratio test, the convention of
#'     `anova.multinom()`, or a Wald test under a robust `vcov`.}
#'   \item{`outcome_labels`}{For a single `multinom` or `mblogit` model,
#'     the labels of the category spanners: one per non-reference outcome
#'     category, unique, in model order. The AME-only group of the reference
#'     category, when shown, keeps its own name, and `FALSE` changes
#'     nothing, as there is no Outcome row to remove: the title names the
#'     outcome. In a stack, its panel takes an Outcome row by the rule of
#'     `r spicy:::.sec_link("Outcome row", "table_regression")`
#'     in [table_regression()], the label once, across its
#'     columns.}
#'   \item{`model_labels`}{Refused for a single multinomial model: its
#'     column groups are outcome categories, relabeled by `outcome_labels`.}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Multinomial")`
#'
#' AME: whether the average-marginal-effects columns are available;
#' `per outcome` is one effect per outcome category, `per alternative` one
#' per alternative of the choice. Exponentiate: what
#' `exponentiate = TRUE` gives. Blocks: how the class lays out its
#' coefficient rows. vcov: the values of `vcov` the class accepts. The same
#' rows are returned by
#' `subset(table_regression_models(), family == "Multinomial")`.
#'
#' @section What the table shows:
#' **A single `multinom` or `mblogit` model.** Predictors as rows, one
#' column group per non-reference outcome category (spanner = category
#' name). The note `Reference outcome: <level>.` names the base category
#' (Stata's "base outcome" line), and `outcome_labels` relabels the spanners
#' (e.g. `"Student vs Employed"`). The fit statistics print once, under the
#' first group. When per-category AMEs are requested, the reference category
#' appears as a last, AME-only group: its coefficient cells are empty, since
#' the reference has no equation, and its AMEs complete the zero sum across
#' categories. The default `show_columns` compacts to B, SE and p as for
#' several models; request atomic tokens to restore the intervals.
#'
#' The categories of an outcome given as a matrix of counts are named by its
#' columns. A column without a name takes its rank, as nnet names those of a
#' matrix without column names: `cbind(m - s, s)` has the categories `1` and
#' `s`. So does a level that is the empty string.
#'
#' **Several of these models, or `nested = TRUE`.** One row per
#' (category, predictor) pair: categories within models would need two
#' spanner levels. `tidy()` and `output = "long"` always return the long
#' form (`"<category>: <term>"` rows), whatever the display;
#' [as_structured()] and `output = "data.frame"` follow the displayed
#' table (one column set per category), as they do for every other layout.
#'
#' **An `mlogit` model.** Two segments, the presentation of Stata's
#' `asclogit`. The `All alternatives` section holds the coefficients
#' of the alternative attributes, one row each, shared across
#' alternatives. Then one section per non-reference alternative collects
#' its intercept and its case-specific coefficients, each against the
#' reference that the note names (`Reference alternative: <level>.`). The
#' `n` row counts choice situations, not the rows of the long-format data.
#' `keep`, `drop`, `labels` and `output = "long"` name a coefficient after
#' its term and its alternative, `"income:boat"`. An interaction carries its
#' whole term, `"income:age:boat"`, where mlogit writes `"income:boat"` a
#' second time. [inline()] takes the section, then the coefficient:
#' `inline(tbl, "boat", "income", "b")`, and for a shared one
#' `inline(tbl, "All alternatives", "price", "b")`.
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Average marginal effects of an mlogit model:
#' `r spicy:::.sec_anchor("Average marginal effects of an mlogit model")`
#' Each effect stands in the section of the alternative whose probability it
#' changes, on the row of its coefficient when there is one. The reference
#' alternative has no coefficient: its section comes last and holds AMEs
#' only.
#'
#' A predictor of the chooser (`income`, one value per choice situation) has
#' one effect per alternative, and these effects sum to zero, as for
#' `multinom`. A predictor that varies across the alternatives (`price`) has
#' its own effects only: that of the price of an alternative on the
#' probability of the same alternative. The effects on the probabilities of
#' the other alternatives are not shown, and the note says so.
#'
#' The effects are averaged over the choice situations, with the weights of
#' the fit. A situation from which an alternative is absent counts with a
#' probability and an effect of 0 for it. The standard errors come from the
#' delta method on the covariance matrix of the coefficients. Under
#' `ame_type = "sd"`, the standard deviation of a predictor that varies
#' across the alternatives is taken over all the rows of the long data, and
#' that of a predictor of the chooser over the choice situations. It is
#' weighted too: a row counts with the weight of its choice situation.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The coefficients are tested by Wald z. The standard errors of a
#' `multinom` fit do not depend on the units of the predictors. Those of
#' `summary()` do: they are wrong for a predictor that takes large values,
#' such as an income in francs. They can also be several times too small
#' when the predictors separate a category from the others, and are too
#' small for a fit made with `censored = TRUE`.
#'
#' The standard errors of an `mblogit` fit do not depend on the units either.
#' Beside an income in francs and its square, `summary()` can give none.
#'
#' For `multinom` and `mblogit`, `"HC0"` is the sandwich of the scores of
#' the observations, without a small-sample factor, and `"CR0"` the same
#' with the scores summed by cluster. `"CR1"` scales the CR0 sandwich by
#' \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. `mlogit` takes
#' `"CR0"` and `"CR1"`, by clusters of choice situations. A row of a
#' matrix of counts is one observation. For `multinom` the three
#' need \pkg{sandwich} >= 3.1-2, which added its `estfun()` method.
#' The AME columns follow the variance. Under a robust `vcov`, a nested
#' hierarchy is tested by the Wald chi-square of the added coefficients on
#' the robust matrix.
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' A `multinom` or an `mblogit` fit defaults to
#' `r spicy:::.render_fit_stats_default("multinom")`, an `mlogit` fit to
#' `r spicy:::.render_fit_stats_default("mlogit")`, its `n` counting choice
#' situations. See
#' `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#' in [table_regression()].
#'
#' @section What is refused, and why:
#' \itemize{
#'   \item `"HC1"` to `"HC5"` for `multinom` and `mblogit`: HC1 scales HC0 by
#'     a factor defined for a model with one equation, and the others correct
#'     each residual by its leverage, which is not defined for a model with
#'     several linear predictors.
#'   \item `HC*` for `mlogit`: [sandwich::vcovHC()] computes a result for
#'     it but mis-scales the meat for its per-chooser score structure.
#'   \item `"CR2"` and `"CR3"`, which correct each residual by its leverage,
#'     `"CR1S"`, the scaling of a linear regression, `"bootstrap"` and
#'     `"jackknife"`.
#'   \item An `mblogit()` fit with random effects or with an estimated
#'     dispersion (`dispersion =`), and the conditional logit models of
#'     `mclogit::mclogit()`.
#'   \item An outcome with two categories of one name, such as
#'     `cbind(a = n1, b = n2, b = n3)`: the table could not tell their rows
#'     apart.
#'   \item The AME columns for an `mlogit` fit that is not a multinomial
#'     logit (`nests`, `rpar`, `heterosc`, `probit`): its probabilities do
#'     not have the closed form the standard error is derived from. They are
#'     refused too for a fit with a coefficient held at a value
#'     (`constPar`).
#'   \item `model_labels` for a single `multinom` or `mblogit` model,
#'     `ci_method = "profile"` and `standardized`.
#' }
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; the
#'   [Multinomial regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-multinomial.html)
#'   article.
#'
#' @references
#' Agresti, A. (2002). *Categorical data analysis* (2nd ed.). Wiley.
#' \doi{10.1002/0471249688}
#'
#' @examples
#' if (requireNamespace("nnet", quietly = TRUE)) {
#'   fit <- nnet::multinom(employment_status ~ age + sex,
#'                         data = sochealth, trace = FALSE)
#'   print(table_regression(fit, exponentiate = TRUE))
#' }
#'
#' @name table_regression_multinomial
NULL
