#' Regression coefficient summary table
#'
#' @description
#' Publication-ready coefficient table from one or more fitted
#' regression models: linear and generalized linear models, robust,
#' instrumental-variable, quantile and fixed-effects estimators,
#' mixed-effects and GEE models, ordinal, multinomial, count and
#' two-part models, survival models, survey-design fits, additive,
#' beta-regression and sample-selection models, and Bayesian fits,
#' `r nrow(spicy:::.supported_models_registry())`
#' model classes listed by [table_regression_models()]. Several fits,
#' of one class or of several, go side by side in one table. For `lm`
#' and `glm`, it supports standardized coefficients
#' (\eqn{\beta}{beta}), average marginal effects (AME), partial
#' effect sizes (*\eqn{f^2}{f^2}* / *\eqn{\eta^2}{eta^2}* /
#' *\eqn{\omega^2}{omega^2}* and partial *F* for `lm`; partial
#' *\eqn{\chi^2}{chi-squared}* or partial *F* for `glm`), pseudo-\eqn{R^2}{R^2}
#' and deviance \eqn{R^2}{R^2} (`glm`), and a full vocabulary of variance
#' estimators
#' (classical / HC* / cluster-robust with Satterthwaite-corrected
#' df / bootstrap / jackknife). `glm` covers binomial / poisson /
#' Gamma / inverse.gaussian / quasi families with any link.
#'
#' @details
#' # Pages by model family
#'
#' `r spicy:::.sec_anchor("Pages by model family")`
#' This page documents every argument. What is specific to one family of
#' models (its own arguments and the values the shared ones take for it)
#' is on the page of that family:
#'
#' `r spicy:::.render_family_pages_md()`
#'
#' [table_regression_models()] lists every supported class. The
#' tokens of `show_columns` and `show_fit_stats` are on
#' [table_regression_tokens].
#'
#' # Classes without a table of their own
#'
#' `r spicy:::.sec_anchor("Classes without a table of their own")`
#' A class that is not in [table_regression_models()] is refused by
#' default (`spicy_unsupported`). With `fallback = "broom"` or `fallback = "parameters"`, its
#' rows come from `broom::tidy(fit, conf.int = TRUE, conf.level =
#' ci_level)` or `parameters::model_parameters(fit, ci = ci_level)`: one
#' row per coefficient under the name the tidier gives it, without factor
#' headers or reference rows, and the estimate, standard error, interval,
#' test and p-value the tidier returns (a quantity it does not return is
#' shown as missing; under the default `show_columns`, a standard-error,
#' interval or p-value column empty for every model is left out). A model with several components, responses or levels
#' has its terms prefixed by them (`"count: x"`); random-effect rows are
#' not shown. The title names the outcome when the fit has a formula. The
#' note names the tidier in place of the standard errors, and the fit
#' statistics are n, AIC, BIC and the log-likelihood when the fit returns
#' them. spicy does not know how these numbers were computed, so a robust
#' `vcov`, `cluster`, the AME columns, `standardized`, `exponentiate` and
#' `nested` are refused for such a model.
#'
#' A fit whose class sits in front of a supported one, such as
#' `c("lm.beta", "lm")`, is not read as its parent: the parent's table
#' would describe the parent's model. Such a fit has a table only when
#' spicy has checked that it is the table of the model: `mgcv::bam()`,
#' `brglm2::brnb(type = "ML")`, `dynlm::dynlm()`, `logbin::logbin()`,
#' `rsm::rsm()`, `forecast::tslm()`, a `coxph()` fit with a `ridge()` or a
#' sparse `frailty()` term, a `survreg()` fit with a `ridge()` term, and
#' `svyglm()` and `svycoxph()` fits on replicate weights. Any other
#' subclass is refused (`spicy_unsupported_class`). The message names the
#' class and, when there is one, a supported way to fit the model. A class
#' you added to a fit yourself, without changing the fit, is removed first:
#' `class(fit) <- setdiff(class(fit), "myclass")`.
#'
#' `fallback` also builds the table of a subclass spicy does not know, and
#' of those it refuses by name when a tidier returns the numbers of their
#' `summary()`. With either value: `survival::clogit()`,
#' `brglm2::bracl()`, `gnm::gnm()` and `survey::svysurvreg()`. With
#' `"parameters"`: `blme::blmer()` and `bglmer()`, `brglm2::brmultinom()`,
#' `gamlss::gamlss()`, `mclogit::mclogit()`, `nlme::nlme()` and `gnls()`,
#' `robustbase::nlrob()`, `scam::scam()` and `survey::svyivreg()`. With
#' `"broom"`: a `coxph()` fit with a `pspline()` or a non-sparse
#' `frailty()` term. Every other class refused by name stays refused: its
#' message names a supported fit of the same model, or no tidier reads it
#' right.
#'
#' # Models fitted on imputed data
#'
#' `r spicy:::.sec_anchor("Models fitted on imputed data")`
#' A model fitted on multiply imputed data sets gives one table of pooled
#' estimates. Pass what `with()` returns: a `mira` object of mice,
#' `with(imp, lm(y ~ x))`, or a `mitml.result` of mitml. It can stand
#' beside other models in a list. For any other list of fits, one per data
#' set, use `mice::as.mira()`. The result of `mice::pool()` is refused, as
#' it no longer holds the fits. The classes pooled are `lm`, `glm`,
#' `MASS::glm.nb`, `MASS::polr`, `ordinal::clm`, `nnet::multinom`,
#' `mclogit::mblogit`, `survival::coxph`, `lme4::lmer`, `lmerTest::lmer` and
#' `lme4::glmer`.
#' Another class is refused.
#'
#' The coefficients, the cut-points, the non-proportional and scale effects
#' of a `clm`, the average marginal effects, the standardized coefficients
#' and the survival estimands of a `coxph` are computed in each data set and
#' combined by Rubin's rules (Rubin 1987), and so are their standard errors,
#' robust ones included. `standardized` scales each data set by its own
#' standard deviations. The horizon of
#' `"rmst"` must be one number: `tau = "minmax"` is refused when it gives
#' another time from one data set to another. With `cluster`
#' as a formula or a column name, the clusters are read in each data set.
#' Tests and intervals use the t distribution with the degrees of freedom
#' of Barnard & Rubin (1999). They start from the complete-data df, those
#' of the ordinary table of the same model: infinite where that table
#' tests on z, which gives the df of Rubin (1987). `mice::pool()` starts
#' from the residual df for every class: `df = "residual"` gives its
#' results, but for a `clm` with a predictor both in its formula and in
#' `scale =`, whose two effects `mice::pool()` averages as one. Three classes
#' need them as a number: an `mblogit`, a `coxph`, for which they are
#' the events less the coefficients, and a mixed model, from which it also
#' subtracts the variance parameters. `exponentiate = TRUE` applies to the
#' pooled coefficient and its interval.
#'
#' `"partial_f"` tests each term with the D1 statistic, an F for every
#' class: the Wald test at the pooled estimates (van Buuren 2018, section
#' 5.3). Its denominator df are those of Li, Raghunathan & Rubin (1991)
#' when the complete-data df are infinite and of Reiter (2007) when they
#' are finite. With finite df and `k (m - 1)` at most 4, for `k`
#' coefficients and `m` data sets, they are `(k + 1) / 2` times the
#' Barnard-Rubin df, never above the complete-data df. A term of one
#' coefficient has the test of that coefficient. The cell is empty, and
#' the note says so, when the complete-data df are too few. A term of
#' `nominal =` in a `clm` has one effect per cut-point: its cell is empty,
#' and `nested = TRUE` tests it against the model without it.
#'
#' `nested = TRUE` tests the coefficients each model adds to the previous
#' one with the same D1 statistic, whatever the class: an F-change for an
#' `lm`, a Wald F-change (a Wald chi-square when nothing is missing) for the
#' others. The changes of \eqn{R^2}{R^2}, adjusted \eqn{R^2}{R^2} and
#' \eqn{f^2}{f^2} are those of the pooled \eqn{R^2}{R^2}. Both models must be
#' fitted on the same imputed data sets, and the second must hold every
#' coefficient of the first. A `clm` that moves a predictor of the first
#' to `nominal =` holds it too, and the test is that its effect is the same
#' at every cut-point. Otherwise the statistics are empty and a
#' warning gives the reason. The changes of AIC, BIC and deviance are refused.
#'
#' The \eqn{R^2}{R^2} of an `lm` is standardized before pooling (van Ginkel
#' 2020): the sum, over the columns of the design, of the mean correlation
#' with the outcome times the mean standardized coefficient. The adjusted
#' \eqn{R^2}{R^2} puts it in the formula of `summary.lm()` (van Ginkel &
#' Karch 2024). It is not shown when the number of observations or the
#' residual df vary between the data sets, and neither is shown with an
#' offset. The variances and the covariances of the random effects are
#' averaged, as is the correlation of a structured covariance (`ar1()`,
#' `cs()`), without a standard error, and the ICC is computed from the
#' variances. AIC, BIC, the log-likelihood and the
#' pseudo-\eqn{R^2}{R^2} are not shown: no accepted rule combines them.
#' `show_columns = "fmi"` adds the fraction of missing information, and
#' `tidy()` gives it with the other quantities of Rubin's rules.
#'
#' The fits must estimate the same parameters. The table is refused when a
#' level of a factor, or its reference level, is not in every data set,
#' when the levels of the outcome are not the same or not in the same order,
#' when the link, the thresholds, `nominal =` or `scale =` of a `clm`
#' differ, when the random effects of a mixed model or the structure of
#' their covariance do, and when the columns of a term are computed from an
#' imputed variable, as those of `poly(x, 2)`, `splines::ns(x, 3)`,
#' `scale(x)` or `I(x - mean(x))`. Use raw polynomials, fixed knots, or a
#' fixed center and scale. The last form is not detected when the data of
#' the fits are no longer found. Nor is a numeric 0/1 outcome coded the
#' other way round in one data set, as it has no levels to compare: check
#' its coding before fitting. A bootstrap or jackknife `vcov` is not
#' available for these models.
#'
#' # Vocabulary tokens
#'
#' `show_columns` and `show_fit_stats` take tokens that select what the
#' table shows and in what order. Every token, and the fit statistics of
#' each model class, are on [table_regression_tokens].
#'
#' # R-squared of glm and categorical models
#'
#' `r spicy:::.sec_anchor("R-squared of glm and categorical models")`
#' Outside least squares there is no variance to partition, and several
#' \eqn{R^2}{R^2} measures compete. They answer different questions and
#' give different numbers on the same fit, so the row label names the
#' measure, and a report should too (Long & Freese 2014, p. 126). A
#' threshold quoted for one measure, such as 0.2 to 0.4 for McFadden's,
#' does not carry over to another (Hemmert et al. 2018).
#'
#' \itemize{
#'   \item `"pseudo_r2_tjur"`, Tjur's coefficient of discrimination: the
#'     mean predicted probability of the observations with the event
#'     minus that of the observations without it (Tjur 2009). Binomial
#'     models only.
#'   \item `"pseudo_r2_mcfadden"`, McFadden's \eqn{R^2}{R^2}:
#'     \eqn{1 - \log L / \log L_0}{1 - log L / log L0}, the proportional
#'     reduction of the log-likelihood from that of the intercept-only
#'     model, \eqn{L_0}{L0} (McFadden 1974).
#'   \item `"pseudo_r2_nagelkerke"`, Nagelkerke's \eqn{R^2}{R^2}: Cox and
#'     Snell's \eqn{1 - (L_0 / L)^{2/n}}{1 - (L0 / L)^(2/n)} divided by its
#'     largest possible value, \eqn{1 - L_0^{2/n}}{1 - L0^(2/n)}
#'     (Nagelkerke 1991). It is the max-rescaled R-square of SAS and the
#'     Nagelkerke R square of SPSS.
#'   \item `"r2_deviance"`, the deviance \eqn{R^2}{R^2}:
#'     \eqn{1 - D / D_0}{1 - D / D0}, the proportional reduction of the
#'     deviance from that of the intercept-only model (Cameron & Windmeijer
#'     1997). It lies between 0 and 1, and within a family it cannot
#'     decrease when a predictor is added. For a gaussian `glm()` with the
#'     identity link it is the \eqn{R^2}{R^2} of `lm()`. The rows of a GAM
#'     are described in [table_regression_gam].
#' }
#'
#' The intercept-only model keeps the offset and the weights of the
#' fitted model. For a `MASS::glm.nb()` fit it re-estimates theta in
#' McFadden's and Nagelkerke's \eqn{R^2}{R^2}, as Stata's `nbreg` does,
#' and keeps the theta of the fitted model in the deviance
#' \eqn{R^2}{R^2} (Cameron & Windmeijer 1997). By default each model
#' shows the rows of its family:
#'
#' \itemize{
#'   \item A logit on a binary outcome (0/1, a factor or a logical), a
#'     `glm()` or `rms::Glm()`, or a binary `rms::lrm()`: Tjur's \eqn{R^2}{R^2}, then
#'     McFadden's. Tjur's reads on the scale of the predicted
#'     probabilities; McFadden's cannot decrease when a predictor is
#'     added. An `lrm` fitted without `y = TRUE` reads its outcome from
#'     the data, as a `glm()` does; when the data are gone, its Tjur's
#'     cell is a dash and the row leaves its default.
#'   \item The other binomial models (probit, cloglog, a grouped
#'     response), Poisson and negative binomial models, `polr()`,
#'     `clm()`, `multinom()` and an ordinal `rms::lrm()`: McFadden's
#'     \eqn{R^2}{R^2},
#'     which depends less than Cox and Snell's or Nagelkerke's on the
#'     proportion of events (Menard 2000) and is the Pseudo R2 of Stata's
#'     estimation output (Long & Freese 2014, p. 126).
#'   \item The continuous families of `glm()` (gaussian, Gamma, inverse
#'     Gaussian, Tweedie): the deviance \eqn{R^2}{R^2}. McFadden's and
#'     Nagelkerke's are refused for them: the log-likelihood of a density
#'     changes with the unit of the outcome, so the same model gets other
#'     values, even negative ones, when the outcome is rescaled. For a
#'     continuous outcome, the likelihood-ratio index can take large
#'     values, positive or negative (Cameron & Windmeijer 1997, p. 333).
#'   \item The quasi families have no likelihood and no default row.
#' }
#'
#' A table of several models shows the union of their rows. A row is
#' filled for every model that defines the measure, and dashed for the
#' others. Nagelkerke's \eqn{R^2}{R^2} is shown on request only: its
#' rescaling is ad hoc and its values run high (Allison 2014). The
#' deviance \eqn{R^2}{R^2} is available on request
#' for Poisson, negative binomial and quasi models, where McFadden's is
#' lower (Cameron & Windmeijer 1997). For a `MASS::glm.nb()` fit both
#' deviances take the theta of the fitted model. It is refused for
#' binomial, ordinal and multinomial models, where it equals McFadden's.
#'
#' A binomial model is measured on its individual trials, whatever the
#' layout of its data: a `cbind(successes, failures)` response, a
#' proportion with the trials as `weights`, and 0/1 rows weighted by
#' counts give the McFadden, Nagelkerke and Tjur \eqn{R^2}{R^2} of the
#' same model fitted to the expanded 0/1 rows. The likelihood is that of
#' the trials, n is their number, and Tjur's means are weighted by them.
#' For every family, the n of Nagelkerke's formula is the sum of the
#' weights. Weights that are counts thus give the values of the expanded
#' data, and non-integer weights give those of the weighted
#' log-likelihood `glm()` maximizes, which do not change when the weights
#' are rescaled. The `n` row still counts rows.
#'
#' Tjur's \eqn{R^2}{R^2} depends more than McFadden's on the proportion of
#' events: in a simulated logit with fixed slopes, taking that proportion
#' from 0.50 to 0.05 moves Tjur's from 0.21 to 0.07 and McFadden's from
#' 0.16 to 0.13. It can decrease when a predictor is added (Tjur 2009,
#' p. 370; Allison 2014). It is at least 0 for a logit with an intercept,
#' but a fixed offset can make it negative, and it is shown with its sign.
#' On request it is also computed for the other links, as the same
#' difference of means, although the mean predicted probability equals
#' the proportion of events for a logit with an intercept (Tjur 2009,
#' p. 366), and not in general under the other links.
#'
#' # Multi-model semantics
#'
#' `r spicy:::.sec_anchor("Multi-model semantics")`
#' Pass a single fit or a `list()` of fits. Multi-model layout
#' draws a centered **spanner label** above each model's
#' sub-columns:
#'
#' \itemize{
#'   \item `list("Naive" = m1, "Adjusted" = m2)` -> spanner labels
#'     `"Naive"` / `"Adjusted"`. Partial naming (`list("Naive" = m1, m2)`)
#'     auto-fills missing slots as `"Model <position>"`.
#'   \item `list(m1, m2)` (unnamed) -> if all response variables
#'     differ, each outcome becomes the spanner label of its model
#'     and the redundant Outcome body row is suppressed. The outcome
#'     is named as in the title: its name (from `formula(fit)[[2]]`),
#'     or its `label` attribute under `labels = TRUE`. If DVs match,
#'     the labels default to `"Model 1, 2, ..."`.
#'   \item Models with different outcomes under headers of spicy's own
#'     (`"Model 1"`, ...) get an Outcome body row under the headers; named
#'     models do not. See `r spicy:::.sec_link("Outcome row")`.
#'   \item `model_labels = c("A", "B")` overrides everything.
#' }
#'
#' A default label is worded in the language of the table
#' (`options(spicy.language)`), over the columns and in the notes that
#' cite the model; the column names of `as.data.frame()` and
#' [as_structured()] keep the English one (`"Model 1: B"`).
#'
#' Duplicate explicit names in the list are rejected
#' (`spicy_invalid_input`): they would silently collide in the
#' internal model_id key. So is a name that collides with the
#' auto-filled label of another slot (`list("Model 2" = m1, m2)`):
#' two models under one spanner cannot be told apart in the table,
#' nor addressed by [inline()]. Rename the model, or pass
#' `model_labels`.
#'
#' ## Outcome row
#'
#' `r spicy:::.sec_anchor("Outcome row")`
#' Under `outcome_labels = NULL`, the Outcome row is shown when the models do
#' not all have the same outcome and the column headers are spicy's own:
#' `"Model 1"`, `"Model 2"`, ... for unnamed models that share an outcome, or
#' for the models a partly named list leaves unnamed. Otherwise the row is
#' left out: the title names an outcome all the models share, the column
#' headers name the outcomes of unnamed models when they all differ, and
#' labels given to every model (in the list or by `model_labels`) head the
#' columns as typed. With a vector of `outcome_labels`, the spanner stays as
#' `"Model 1, ..."` unless `model_labels` is also supplied.
#'
#' The console, flextable, Word, Excel and tinytable (HTML, LaTeX, Typst, and
#' Word from tinytable 0.20.0) print each label across the columns of its
#' model. gt, which merges no cells of the body, moves the row into the
#' header: each label spans the columns of its model, under the model's name.
#' A stacked gt table and the markdown grid of tinytable keep the label in
#' the first column of the model, so a long label widens that column.
#'
#' ## Stacked layout
#'
#' `r spicy:::.sec_anchor("Stacked layout")`
#' `layout = "stacked"` sets the models one under the other, one panel
#' per model, through [table_stack()]. Each panel is exactly the table
#' `table_regression()` gives that model alone, with the same arguments:
#' its default columns (`"all_b"`, the confidence interval included), its
#' reference rows, blocks and fit statistics. A row with the label of the
#' model opens each panel: `model_labels`, else the names of `models`,
#' else the outcomes when they all differ, else "Model k". The panels
#' share one column header when they have the same columns, and each opens
#' with its own header otherwise (an odds ratio beside a coefficient, a
#' multinomial model with its outcome categories in columns). Models with
#' different outcomes whose panels are labeled "Model k" open each panel
#' on an Outcome row, under its label row (`outcome_labels`), as the
#' tables built alone do in [table_stack()]; a label given in the list or
#' by `model_labels` takes no row. `vcov`
#' and `cluster` lists give each panel its own estimator. Under
#' `nested = TRUE`, the change statistics of each
#' model sit in its own panel, labeled "vs" the model before it. The type
#' of each model, its standard errors and the adjustment of its p-values
#' are worded as in the note of the models side by side, each panel named
#' by its label; the other sentences each open with the labels of the
#' panels they concern. A warning or an error names a model as the
#' side-by-side table does. `tidy()`, `glance()` and `output = "long"`
#' return the rows of the models side by side, under a leading `panel`
#' column, with one exception: under `keep` or `drop`, a multinomial
#' model returns the rows its panel shows, selected by its terms as in
#' its table alone (`"age"`),
#' where side by side the patterns meet terms named with their outcome
#' (`"Student: age"`). `output = "data.frame"` binds the data frames of
#' the panels by rows. A `keep`, `drop` or `show_intercept = FALSE` that
#' leaves a panel without a coefficient row is an error: side by side,
#' such a model keeps its fit statistics beside the others.
#'
#' In the panels, the Outcome row follows the rule of
#' `r spicy:::.sec_link("Outcome row")`, the
#' labels of the panels taking the place of the column headers; a vector of
#' `outcome_labels` gives each panel its label. [table_stack()] applies the
#' rule to tables built separately, a table built with
#' `outcome_labels = FALSE` taking no row. Under `add_rows`, each panel takes
#' its model's column and keeps the subheadings; a row filled for other
#' models only is left out of the panel.
#'
#' # Inference and standard errors
#'
#' `r spicy:::.sec_anchor("Inference and standard errors")`
#' `vcov` selects the variance-covariance estimator:
#'
#' \itemize{
#'   \item `"classical"`: OLS, or WLS for a weighted fit (lm) /
#'     Fisher information (glm).
#'   \item `"HC0"` to `"HC5"`: heteroskedasticity-consistent
#'     (via [sandwich::vcovHC()]).
#'   \item `"CR0"` to `"CR3"`: cluster-robust with
#'     Satterthwaite-corrected df (via [clubSandwich::vcovCR()]).
#'     Requires `cluster`.
#'   \item `"kenward-roger"`: the Kenward-Roger adjusted variance and
#'     degrees of freedom of an `lmer()` fit by REML (via
#'     `pbkrtest::vcovAdj()`; see [table_regression_mixed]).
#'   \item `"bootstrap"`: nonparametric or cluster bootstrap
#'     (`boot_n` replicates).
#'   \item `"jackknife"`: leave-one-out / leave-one-cluster-out.
#' }
#'
#' For multi-model use, both `vcov` and `cluster` accept a single
#' value (recycled to all models) or a list (one per model). The
#' same fit can appear several times with different estimators to
#' compare standard errors side-by-side.
#'
#' The resampling estimators of `lm` and `glm` fits, `MASS::glm.nb()`
#' included, refit each replicate on resampled rows of the fixed evaluated
#' design. Resampling that fails on nearly every replicate raises
#' `spicy_resampling_failed` rather than silently reporting a different
#' estimator.
#'
#' The note names the estimator of each model under the name every
#' class shares, "classical" followed by what it rests on
#' ("classical (OLS)", "classical (Fisher information)" for every fit by
#' maximum likelihood, "classical (model-based)" for `lmer`, `lme` and
#' `gls`), "heteroskedasticity-robust (HC3)" or "cluster-robust (CR2),
#' clusters by id". The distribution of the tests is named once, by a
#' sentence of its own, where it is not read off the class: "P-values and
#' CIs: t distribution with cluster-robust Satterthwaite df." under `"CR0"`
#' to `"CR3"`. The sentence names what the table shows: "P-values" for a
#' p column or stars, "Tests" for a t or df column without them, "CIs"
#' for an interval column built on that distribution. A table that shows
#' none of them (`show_columns = c("b", "se")`) has no such sentence. The
#' AME columns count as those of the coefficients do when the AME are
#' tested on the same distribution. Where they are not, an "AME
#' inference" sentence gives theirs, printed only with an `ame_p`,
#' `ame_ci` or `ame_df` column, or with stars beside `ame`. In a table of
#' several models, a sentence that holds for some of them only opens with
#' their names ("Model 1: P-values: ...").
#'
#' The distribution of the tests of `lm` fits is in [table_regression_lm],
#' that of `glm` fits in [table_regression_glm], both for the coefficients
#' and the AME. `df` replaces it, for the B and the AME rows alike.
#' For other classes the t-vs-z axis follows the estimator's native
#' reference distribution (e.g. `glmmTMB`, survival, ordinal,
#' `betareg`, `mlogit` use z; `lm`, `lme`, `lmer`, `rms::ols` use t).
#'
#' A single `nnet::multinom` model sets its outcome categories as column
#' groups; see [table_regression_multinomial]. A sample-selection model
#' sets its two equations as column groups; see [table_regression_tobit].
#'
#' ## Reference distribution of the tests
#'
#' `r spicy:::.sec_anchor("Reference distribution of the tests")`
#' `df` changes the distribution, never the standard errors. The statistic
#' stays. The p-value and the interval (estimate plus or minus the quantile
#' times the standard error, on the link scale under `exponentiate = TRUE`)
#' are recomputed. This reaches the coefficient rows, the standardized rows,
#' the AME rows and the rows of the threshold, scale and component blocks,
#' under every `vcov`. Under `"CR0"` to `"CR3"` the Satterthwaite df that
#' `df` replaces are not computed, which saves their cost on a large model.
#'
#' Some rows keep their own test: the tests on several df (partial F and
#' chi-squared, the change tests of `nested = TRUE`), the variance
#' components, the edf rows of a smooth, the survival estimands and the error
#' terms of a selection model. The note says that the distribution was set in
#' `df` and, when the table also shows tests that keep theirs, that the
#' sentence covers the coefficients and the AME.
#'
#' Two values are read off the model:
#'
#' * `"clusters"`: `G` is the number of clusters of a variance computed by
#'   clusters (`"CR0"` to `"CR3"`, `"CR1S"`, a bootstrap or a jackknife with
#'   `cluster`; without `cluster`, the groups of a `glmmTMB::glmmTMB()` fit
#'   that has one grouping factor) or of a fit that carries its own clusters
#'   (the `id` of a `geepack::geeglm()`, the `clusters` of an estimatr fit,
#'   the `cluster` of a fixest fit, whose `G` is the smallest of a multiway
#'   clustering, the subjects of an `mmrm::mmrm()` fit under an empirical
#'   variance).
#' * `"residual"`: the df are those of `stats::df.residual()`. A mixed model
#'   (lme4, glmmTMB, nlme, mmrm) takes `n - rank(X)`, the observations less
#'   the coefficients of its fixed part (those of the conditional model for a
#'   glmmTMB fit), as `dfmethod(residual)` of Stata's `mixed` and
#'   `DDFM=RESIDUAL` of SAS PROC GLIMMIX do. A `mgcv::gam()` takes `n` less
#'   its effective degrees of freedom, a `nnet::multinom()` `n` less its
#'   parameters.
#'
#' The `df` column of [table_regression_models()] gives the values each class
#' takes. `Inf` and a number are open to every class with a Wald test.
#' `"residual"` is open where the software of the class tests on residual df,
#' and for `MASS::polr()`, `ordinal::clm()` and `nnet::multinom()`, which
#' `mice::pool()` tests on them. It is refused elsewhere: the other ordinal
#' and multinomial models, zero-inflated and hurdle, survival, censored and
#' beta models,
#' `MASS::rlm()`, `robustbase::glmrob()`, `rms::lrm()` and GEE fits.
#' `robustbase::lmrob()` takes it: its `summary()`
#' tests on t with the residual df, which is also its default. `"clusters"`
#' follows the `vcov` column, and a survey design refuses it because its df
#' are those of the design. A value that a model does not take is an error of
#' class `spicy_unsupported`, as is `df` for a Bayesian fit, for a model read
#' by `fallback`, with a profile-likelihood or bootstrap-percentile interval,
#' and for an `rq` fit under `vcov = "rank"`, whose intervals have no standard
#' error.
#'
#' Stata tests `regress` on t, with `G - 1` df under `vce(cluster)`
#' (`[R] regress`), but `logit`, `poisson` and `glm` on z, a cluster-robust
#' variance included (`[SVY] svy estimation`), and `margins` on z unless the
#' estimation command stores residual df (`[R] margins`). SAS PROC GENMOD
#' tests on z, PROC GLIMMIX a GLM on t with the residual df. A Stata
#' `logistic, vce(cluster)` table is `vcov = "CR1", df = Inf` (see
#' `r spicy:::.sec_link("Examples")`).
#' Software whose variance lacks a small-sample factor (Stata's `ivregress`
#' without `small`) differs by its standard errors, which `df` does not
#' change.
#'
#' ## Confidence intervals
#'
#' `r spicy:::.sec_anchor("Confidence intervals")`
#' `ci_method = "profile"` (`glm` and ordinal `MASS::polr` / `ordinal::clm`)
#' uses the profile-likelihood CI from [stats::confint()]
#' ([MASS::confint.glm()] for `glm`, `confint.polr()` / `confint.clm()` for
#' ordinal fits), asymmetric (Venables & Ripley 2002, Section 7.2, p. 198,
#' and Section 8.4, pp. 220-221).
#'
#' `ci_method = "boot_percentile"` replaces the coefficient CI bounds with
#' equal-tailed percentile intervals of the bootstrap replicates (the
#' [boot::boot.ci()] `type = "perc"` convention; Davison & Hinkley 1997, ch.
#' 5), reusing the same resamples as the bootstrap SEs. The estimate, SE,
#' statistic and p-value remain Wald from the bootstrap covariance, the Stata
#' convention (normal-based table CIs by default, percentile on request via
#' `estat bootstrap`). AME and standardized-beta CIs are not covered. With
#' `exponentiate = TRUE` the percentile bounds are exponentiated (percentile
#' intervals are transformation-respecting).
#'
#' The intervals of a Bayesian fit are described in
#' [table_regression_bayesian].
#'
#' ## Robust SE availability by model class
#'
#' `r spicy:::.sec_anchor("Robust SE availability by model class")`
#' Not every estimator is defined for every class. A robust `vcov`
#' the class cannot honor is refused with `spicy_unsupported_vcov`,
#' instead of a model-based result under a robust label. The
#' values each class accepts, the `vcov` column of
#' [table_regression_models()]:
#'
#' `r spicy:::.render_supported_models_md(columns = c("family", "class", "vcov"))`
#'
#' `"classical"` is the model-based variance, or the variance the fit
#' carries for the classes marked so: `estimatr` and `fixest` fits keep
#' the estimator they were computed with, a GEE fit its own sandwich, a
#' survey fit its design-based variance, a Bayesian fit its posterior.
#' Why the other tokens are refused, and the backend of each class, is
#' on the page of its family (see
#' `r spicy:::.sec_link("Pages by model family")`). `"CR1S"`, the
#' convention of Stata's `regress, vce(cluster)`, is described in
#' [table_regression_lm], and the sandwich of a `MASS::glm.nb()` fit in
#' [table_regression_glm].
#'
#' A fit that carries its own robust variance refuses `HC*`, `CR*` and
#' `cluster`, with a pointer to the options of the fit or the refit to run:
#' [table_regression_gee] for `geeglm()`, [table_regression_mixed] for
#' `mmrm()`.
#'
#' Cluster-robust backends differ by class but are each cross-validated
#' to the field-standard oracle: `lm`/`glm`/`lmer`/`lme`/`ivreg` use
#' \pkg{clubSandwich} (CR2 = Bell-McCaffrey, with Satterthwaite df);
#' `coxph`/`cph` use the Lin-Wei grouped-dfbeta
#' sandwich (identical to `coxph(..., cluster=)`);
#' `survreg` and `tobit` the robust variance of
#' `survreg(cluster = , robust = TRUE)`; `betareg`, `mlogit`, `multinom` and
#' the Poisson and geometric `pscl` two-part fits [sandwich::vcovCL()];
#' `polr`, `clm` and `mblogit` the same sandwich, from the scores of their
#' likelihood. The sandwich of a GAM is described in
#' [table_regression_gam]. These classes, from `survreg` on, take `"CR0"`,
#' the sandwich without a small-sample factor, and `"CR1"`, which scales it
#' by \eqn{G/(G-1)}{G/(G-1)}, `G` the number of clusters. The other `CR*`
#' tokens are refused rather than mapped. `rms` fits use [rms::robcov()]; see
#' [table_regression_lm] for `ols`, [table_regression_glm] for `Glm` and
#' `lrm`, and [table_regression_survival] for `cph`. `glmmTMB` fits use
#' `glmmTMB::sandwich()` (see [table_regression_mixed]), and `vglm` fits the
#' scores of their family (see [table_regression_vglm]). `cluster` length is one
#' entry per observation, except `mlogit` (one per choice situation)
#' and censored `coxph` (one per subject).
#'
#' ## How to specify `cluster`
#'
#' `r spicy:::.sec_anchor("How to specify \x60cluster\x60")`
#' Three accepted forms, in order of preference:
#'
#' \enumerate{
#'   \item **Formula**: `cluster = ~region` (or `cluster = ~region:year`
#'     for the interaction of two variables). The variables are looked
#'     up in `model.frame(fit)` first, then in the original `data`
#'     argument captured by the fit. **Recommended**: independent
#'     of the dataset's name. Several variables form one set of
#'     clusters, their cells. `~region + year` is an error: it could
#'     also mean two-way clustering, as in [sandwich::vcovCL()] and
#'     fixest, which is not computed here. A formula that computes its
#'     clusters, such as `~I(age > 30)`, is one too: make them a column
#'     first. A fixest model fitted with
#'     two-way clusters keeps its own variance, and a panel model (plm)
#'     takes one cluster variable.
#'   \item **String**: `cluster = "region"`. A single column
#'     name resolved the same way as the formula. Convenient but
#'     cannot express interactions.
#'   \item **Vector**: `cluster = df$region`. An atomic vector with
#'     one value per row the model used. When the model dropped rows
#'     with missing values, a vector with one value per row of its data
#'     is matched to the rows it kept. A model fitted with `subset`
#'     needs the formula or the string. Use this when the cluster key is
#'     **derived on the fly** (`cluster = interaction(df$region, df$year)`,
#'     `cluster = as.integer(format(df$date, "%Y"))`), comes from
#'     a **different dataset** with matching row order, or is
#'     otherwise not a column of the model's `data`.
#' }
#'
#' A bare unquoted name (`cluster = region`) is **not** column
#' selection: it is evaluated as an ordinary R variable. If an object
#' `region` exists in the calling environment, its value is used as
#' the **vector** form above; if it does not (the typical "unquoted
#' column name" intent), the call fails with a migration error
#' pointing at `~region` / `"region"`. Bare-name column selection is
#' deliberately unsupported: it would require non-standard evaluation
#' magic that breaks under programmatic use (function wrapping, dynamic
#' column choice, loops).
#'
#' For multi-model use, mix forms freely:
#' `cluster = list(~region, "region", df$region)`.
#'
#' # Hierarchical (nested) model comparison
#'
#' `r spicy:::.sec_anchor("Hierarchical (nested) model comparison")`
#' `nested = TRUE` adds **per-pair change statistics as in-table
#' rows** (APA Manual 7 Table 7.15, p. 219 / Stata `esttab` / SPSS Model Summary
#' convention). Each adjacent pair (M2 vs M1, M3 vs M2, ...)
#' contributes one column of change stats; the FIRST model column
#' gets en-dashes (no previous model to compare to). Validation
#' requires identical `nobs` and identical response variable
#' across all models.
#'
#' **Structural refusals.** Four hierarchies carry no valid change
#' statistic whatever their `nobs` and response, and are refused with
#' `spicy_invalid_input` rather than rendered with empty or
#' meaningless cells:
#' \itemize{
#'   \item *A REML pair whose fixed effects differ*
#'     (`nlme::lme(method = "REML")`, `glmmTMB(REML = TRUE)`); see
#'     [table_regression_mixed].
#'   \item *Two `fixest` fits that absorbed different fixed
#'     effects*; see [table_regression_panel].
#'   \item *Mixed-effects fits from different engines* (`lme4`,
#'     `glmmTMB`, `nlme::lme`); see [table_regression_mixed].
#'   \item *A hierarchy of robust fits* (`MASS::rlm()`,
#'     `robustbase::lmrob()`, `robustbase::glmrob()`). M-estimation minimizes a
#'     bounded loss on the scaled residuals: it partitions no sums of
#'     squares and it is not a likelihood, so there is neither a
#'     likelihood-ratio test nor a partial F to report. Every change
#'     token is refused, including on a single fit or a `nested = FALSE` pair,
#'     where the token is the explicit request. Compare the least-squares fits
#'     (`lm()`) if the hierarchy itself is the question.
#' }
#' In the first three, `nested = FALSE` renders the models side by
#' side instead. A hierarchy that holds a penalized `rms` fit has no change
#' statistics; see [table_regression_lm] and [table_regression_glm].
#'
#' The change test of models fitted on imputed data is described in
#' `r spicy:::.sec_link("Models fitted on imputed data")`.
#'
#' **Pairs without a change test.** The statistic and the p-value of a pair
#' are left empty, with a warning that gives the reason, when the effective
#' degrees of freedom of a GAM grow by less than 1, for an
#' instrumental-variable `feols` fit without a robust variance (two-stage
#' least squares has no likelihood), and when the log-likelihood of the
#' larger model is lower than that of the smaller.
#'
#' Default change tokens auto-injected when `show_fit_stats` is
#' `NULL`:
#' \itemize{
#'   \item All-lm (`rms::ols` included): `c("r2_change", "f_change",
#'     "p_change")` (APA hierarchical regression standard); without the
#'     first for `nls`, which has no \eqn{R^2}{R^2}.
#'   \item All-glm: `c("lrt_change", "p_change")` (Hosmer, Lemeshow &
#'     Sturdivant 2013 Section 2.4; Long & Freese 2014 Section 3.2.4).
#'   \item All-glm whose dispersion is estimated (gaussian, Gamma,
#'     inverse Gaussian, Tweedie, quasi families), and the `feglm`
#'     fits of these families: `c("f_change", "p_change")`, the F test
#'     `anova(test = "F")` reports, \eqn{F = (\Delta D / q) /
#'     \hat\phi}{F = (Delta D / q) / phi} on \eqn{(q, df)}, with
#'     \eqn{\hat\phi}{phi} the dispersion and \eqn{df} the residual
#'     degrees of freedom of the larger model. `"lrt_change"` is
#'     refused for such a hierarchy, the gaussian one excepted: it is
#'     then the likelihood-ratio chi-square of the same `lm()` fits.
#'   \item Any other hierarchy that carries a likelihood
#'     (`survreg`, `polr`, `clm`, `coxph`, `gls`, `betareg`,
#'     `multinom`, `fixest`, ...): the same
#'     `c("lrt_change", "p_change")`.
#'   \item Mixed-effects: see [table_regression_mixed].
#'   \item Quantile (`rq`): `c("f_change", "p_change")`, the
#'     Wald-type test `quantreg::anova.rq()` reports.
#' }
#' To customize, pass the change tokens directly to
#' `show_fit_stats`. The variance-explained change tokens
#' (`"r2_change"`, `"adj_r2_change"`, `"f_change"`,
#' `"f2_change"`) raise `spicy_invalid_input` on any hierarchy
#' whose nested comparison is a likelihood-ratio test: `glm`
#' (`"f_change"` excepted when its dispersion is estimated),
#' and equally every other likelihood class and the
#' mixed-effects families. That comparison reports a chi-square,
#' not a variance-explained change, and the message points at
#' `"lrt_change"` + `"p_change"`. A quantile hierarchy refuses
#' them too, and `"lrt_change"` with them, pointing at
#' `"f_change"` + `"p_change"` instead. `lm`, `rms::ols` and `nls`
#' keep the least-squares tokens.
#'
#' **The change test follows `vcov`.** Under the classical `vcov` the
#' change test is the partial F, the likelihood-ratio test, the F test
#' `anova()` reports for a pair whose dispersion is estimated, or
#' `quantreg::anova.rq()`'s Wald test, as above. Under any other
#' `vcov`, and under the classical token when the fit carries a robust
#' variance of its own, it is the Wald test of the coefficients the
#' current model adds, on the matrix its coefficient rows were computed
#' from: \eqn{W = b' V^{-1} b}{W = b' V^-1 b}, with \eqn{b} the \eqn{q}
#' added coefficients (aliased ones left out) and \eqn{V} their block of
#' the matrix. The test takes the regime of the current model's
#' coefficient tests:
#' \itemize{
#'   \item *F*, in a row labeled "Wald F-change": \eqn{W / q} on
#'     \eqn{(q, df)} degrees of freedom, the convention of
#'     `lmtest::waldtest(test = "F")` and `car::linearHypothesis()`.
#'     It applies to `lm` under `"HC0"`-`"HC5"` (and `"CR1S"`, on
#'     \eqn{G - 1} degrees of freedom), `glm` with an estimated
#'     dispersion under `"HC0"`-`"HC5"`, `rms::ols` under `"CR0"` or
#'     after `rms::robcov()`, `quantreg::rq` under `"iid"` and
#'     `"ker"`, and a fixest fit estimated with a non-iid vcov whose
#'     coefficient tests are t (on fixest's own degrees of freedom, as
#'     `fixest::wald()`): `feols`, and `feglm` with a family whose
#'     dispersion is estimated (gaussian, Gamma, inverse Gaussian and
#'     the quasi families). Under
#'     `"CR0"`-`"CR3"`, `lm`, `glm` (`MASS::glm.nb` included),
#'     `lme4::lmer` and `nlme::lme` use the HTZ test of
#'     `clubSandwich::Wald_test()`, the small-sample correction of their
#'     coefficient tests. Under `"kenward-roger"`, an `lmer` hierarchy uses
#'     the scaled F of `pbkrtest::KRmodcomp()`, on its own denominator df.
#'   \item *Chi-square*, in a row labeled "Wald \eqn{\chi^2}{chi^2}
#'     (change)" that replaces the likelihood-ratio row: \eqn{W} on
#'     \eqn{q} degrees of freedom, the convention of
#'     `lmtest::waldtest(test = "Chisq")`. It applies to `glm` with a
#'     fixed dispersion and `glm.nb` under `"HC0"`-`"HC5"`, `lm` and
#'     `glm` under
#'     `"bootstrap"` and `"jackknife"`, `rq` under `"bootstrap"`,
#'     under `"CR0"` to `coxph` and `rms::lrm` / `cph` / `Glm`,
#'     and under `"CR0"` and `"CR1"` to `glmmTMB`, `survreg`, `tobit`,
#'     `mgcv::gam` and `bam`, `polr`, `clm`, `betareg`, `multinom`,
#'     `mblogit`, `mlogit`, `zeroinfl` and
#'     `hurdle` (not negative binomial); also to
#'     `survreg(robust = TRUE)`, a fixest fit with a non-iid vcov whose
#'     coefficient tests are z (`fepois`, `femlm`, `fenegbin`, and
#'     `feglm` with the binomial or Poisson family), and an `rms` fit of
#'     these classes passed through `robcov()` or a `cph` fit with a
#'     `cluster()` term.
#' }
#' \eqn{\Delta R^2}{Delta R^2}, the information criteria and the
#' deviance change do not depend on the vcov and are unchanged, and a
#' `vcov` list tests each pair with the current model's estimator. The
#' previous model's coefficients must all appear, under the same names,
#' in the current one (`spicy_invalid_input` otherwise). `rq` keeps
#' `anova.rq()`'s test under `"nid"`, its default, and under `"rank"`,
#' which yields no matrix. A Wald test of many constraints in a small
#' sample is liberal: on 219 observations, a block of 19 predictors gave
#' F(19, 178) = 6.91 classically and 9.06 as a Wald HC3 test. The HTZ
#' correction under `"CR0"`-`"CR3"` mitigates it.
#'
#' # Standardized coefficients
#'
#' `r spicy:::.sec_anchor("Standardized coefficients")`
#' `standardized` controls the method when `"beta"` is in
#' `show_columns`:
#' \itemize{
#'   \item `"refit"`: refit on z-scored data. For `lm` both X
#'     and Y are z-scored (Cohen et al. 2003), and for a `glm` of the
#'     same model (Gaussian, or `quasi()` with a constant variance, with
#'     the identity link); for any other
#'     `glm` only numeric X (Long & Freese 2014 Section 4.7.2
#'     "x-standardization"). The intercept is the intercept of the
#'     refitted model: the linear predictor at the mean of each numeric
#'     predictor, at the reference level of each factor and, with an
#'     offset, at an offset of 0.
#'   \item `"posthoc"`: post-hoc scaling. `lm`, and a `glm` of
#'     the same model: \eqn{\beta = B \times SD(X) /
#'     SD(Y)}{beta = B * SD(X) / SD(Y)}; any other `glm`: X-only
#'     \eqn{\beta = B \times SD(X)}{beta = B * SD(X)} (Y is undefined
#'     on the link scale).
#'   \item `"basic"`: like `"posthoc"` but factor dummies are
#'     scaled by their column SD.
#'   \item `"smart"`: Gelman (2008): continuous numeric inputs
#'     are scaled by `2 * SD(X)` (a +/-1 SD swing then spans the
#'     same range as a binary's 0 to 1 step); binary inputs (numeric 0/1
#'     and factor dummies) are left unscaled. (Before 0.13.0 the rule
#'     was applied inverted; see NEWS.)
#'   \item `"pseudo"`: *glm only*. Menard (2004, 2011)
#'     fully-standardized \eqn{\beta = B \times SD(X) / SD(Y^*)}{beta =
#'     B * SD(X) / SD(Y*)}, with \eqn{Y^*}{Y*} the latent variable on
#'     the link scale and \eqn{SD(Y^*) = \sqrt{Var(\hat{\eta}) +
#'     Var_{link}}}{SD(Y*) = sqrt(Var(eta-hat) + Var_link)}
#'     (\eqn{\pi^2/3}{pi^2/3} logit, `1` probit, \eqn{\pi^2/6}{pi^2/6}
#'     cloglog). Binomial families only; non-binomial returns NA with a
#'     `spicy_caveat`.
#'   \item `"none"` (default): no \eqn{\beta}{beta} computed.
#' }
#'
#' The methods each class takes are in the `standardized` column of
#' [table_regression_models()]; see also [table_regression_mixed] and
#' [table_regression_bayesian]. A class without any raises
#' `spicy_unsupported_standardized` rather than rendering an empty beta
#' column.
#'
#' **Weights.** For a weighted fit, every method uses weighted standard
#' deviations, and `"refit"` weighted means. The weights are scaled to
#' sum to n, the number of rows of positive weight, and the variance
#' takes the denominator n - 1, so the result does not depend on the
#' scale of the weights. The integer prior weights of a binomial or
#' quasi-binomial fit (`glm`, `glmer`, `glmmTMB`) are numbers of trials,
#' as R defines them, and so are the trials of a grouped Bayesian fit
#' (`trials()` of brms, a two-column response of rstanarm): the
#' denominator is sum(w) - 1, and a grouped fit gives the
#' \eqn{\beta}{beta} of its 0/1 rows. The weights of a Bayesian fit
#' without trials weight the likelihood and follow the general rule.
#'
#' **Interactions and transforms.** Under `"refit"`, an interaction's
#' \eqn{\beta}{beta} is the coefficient of the product of the z-scored
#' components, the recommended treatment for such models (Cohen et
#' al. 2003 Section 7.5; Aiken & West 1991; Friedrich 1982). Under
#' `"posthoc"`, `"basic"`, and `"smart"`, the product / transformed
#' design column is treated as a single numeric column and scaled by
#' its own SD (under `"smart"`, by `2 * SD` when the product column is
#' continuous; a binary product column, e.g. a binary-by-binary
#' interaction, stays unscaled like any binary input), the convention of
#' SPSS beta, Stata `regress, beta`, SAS PROC REG `STB`, and
#' `lm.beta::lm.beta()`, identical to
#' `effectsize::standardize_parameters(method = "basic")` on those
#' columns. The two conventions differ whenever the components are
#' correlated; a `spicy_caveat` warns and the footer names the
#' convention actually used. `"refit"` declines formulas with inline
#' transforms (`log(x)`, `poly()`, `factor()` written in the formula):
#' the model frame's evaluated columns cannot be re-evaluated on
#' z-scored data, so spicy falls back to `"posthoc"` with a warning
#' (`effectsize`'s refit instead standardizes *before* the transform,
#' a different estimand). Pre-build transformed columns in `data`
#' for an exact refit.
#'
#' # Exponentiated coefficients
#'
#' `r spicy:::.sec_anchor("Exponentiated coefficients")`
#' Under `exponentiate = TRUE`, `B`, the CI bounds, and the SE (delta method:
#' `SE_OR = OR x SE_log-odds`) are `exp()`-transformed for links where the
#' result is a ratio:
#'
#' * Logit: `OR`.
#' * Log: `IRR` / `RR` / `MR` per family, generic `exp(B)` for other log-link
#'   families, a genuine ratio of means.
#' * Binomial / ordinal cloglog: `HR`, grouped-time proportional hazards
#'   (Prentice & Gloeckler 1978). For the ordinal (cumulative) cloglog model
#'   the displayed `HR` is `exp(-B)`, not `exp(B)`; see
#'   [table_regression_ordinal].
#'
#' The statistic and p-value stay on the link scale (invariant under monotone
#' transformation). Any other link than these and the identity (probit,
#' cauchit, inverse (the `Gamma()` default), `1/mu^2`, sqrt, ordinal
#' `loglog`, ...) raises `spicy_invalid_input`: the exponential of such a
#' coefficient has no ratio interpretation, and reporting it would mislabel
#' the estimate (under ordinal `loglog`, it is a hazard ratio on the
#' reversed response ordering). Report response-scale effects for those
#' models via the AME column instead. The models of `mlogit()` whose odds
#' ratio depends on more than one coefficient are refused as well; see
#' [table_regression_multinomial].
#'
#' The displayed CI is the link-scale CI with exponentiated endpoints (Wald
#' or profile per `ci_method`), so it is asymmetric around the ratio and
#' cannot be reconstructed as `estimate +/- q x SE`. The delta-method SE
#' follows the Stata convention (`[R] logistic`, Methods and formulas:
#' `se(OR) = OR x se(b)`), and the log-scale CI endpoints carry the
#' uncertainty more faithfully than this SE. The footer states the SE scale
#' and the CI asymmetry whenever an SE column is displayed. It also names
#' what a displayed intercept estimates once exponentiated, which is no
#' ratio: the baseline odds (logit), risk (binomial log), rate (count
#' families, log) or mean (other log-link families) at the reference profile.
#'
#' A vector with one value per model can be named. The values then go to the
#' models by name: `list(a = m1, b = m2)` with
#' `exponentiate = c(b = TRUE, a = FALSE)`. The names must be those of the
#' models, each once. A model given `TRUE` that has no ratio scale is named
#' in a `spicy_ignored_arg` warning.
#'
#' # Average marginal effects
#'
#' `r spicy:::.sec_anchor("Average marginal effects")`
#' `ame_type` sets the quantity the AME columns report for a continuous
#' predictor. `"slope"` is that of Stata's `margins, dydx()`. The standard
#' deviation of `"sd"` is that of the predictor in the estimation sample
#' (under weights, the weighted one that `standardized` uses). `"unit"` and
#' `"sd"` are the uncentered unit and standard-deviation changes of Long and
#' Freese (2014), averaged over the observations as in Mize, Doan and Long
#' (2019). A date counts in days, a date-time in seconds and a `difftime`
#' in its own unit.
#'
#' The step is taken on the variable as it is in the data, before any
#' transformation the formula applies (`log(x)`, `poly(x, 2)`). For the
#' observations with the highest values, it can carry the predictor beyond
#' the values observed: the prediction there is an extrapolation of the
#' model. Gelman and Pardoe (2007) consider changes only in the region of
#' support of the data.
#'
#' `"sd"` is not the `"sd"` shortcut of [marginaleffects::avg_comparisons()],
#' which moves every observation between the same two values, the mean minus
#' and the mean plus half a standard deviation. For an unweighted fit and
#' marginaleffects' default forward contrast, it equals
#' `avg_comparisons(fit, variables = list(x = sd(x)))`, the standard
#' deviation taken over the rows the fit used.
#'
#' The three quantities agree when the prediction is linear in the predictor
#' (an `lm` without transformed terms: `"unit"` equals the slope, `"sd"` the
#' slope times the standard deviation). Under a non-identity link they
#' differ, the more so as the coefficient grows: with a log link and no
#' interaction, the slope is `b * mean(mu)` and the change for one unit
#' `(exp(b) - 1) * mean(mu)`. `"unit"` is the quantity the sentence "one more
#' unit of X goes with ... more of Y" describes; the slope only approximates
#' it.
#'
#' Weighted fits average with the same weights under every value,
#' per-category models (ordinal, multinomial) report the quantity for each
#' category probability, and Bayesian fits summarize its draws. An offset
#' that reads a predictor counts in its AME, `offset(log(x))` beside `x`. What
#' the AME of a mixed model does with the random effects (`ame_re`) is
#' described in [table_regression_mixed]. The AME of a `survreg()` fit is on
#' the median survival time ([table_regression_survival]).
#'
#' For most classes, the standard error of an AME rests on numerical
#' derivatives, exact to about 1e-4 of its value: the one of a linear term
#' of an `lmer()` fit can differ from the standard error of its coefficient
#' at the fifth digit. Beside a predictor that separates the outcomes they may
#' not settle: the AME is then shown without SE, CI and p, with a warning.
#'
#' The AME is averaged over the data the model was fitted on, read again from
#' the environment of the fit when the table is built: when they have changed
#' since (rows dropped, values recoded), the AME cells of that model stay
#' empty, with a warning. A mean or another statistic computed in the
#' formula (`I(age - mean(age))`, `cut(age, 3)`) is held at its value in the
#' data of the fit. The variable of a term that has no such value,
#' `rank(age)` or `ave(age, g)`, has no AME, with a warning: compute the
#' column in the data before the fit. Nor has a term that names no column of
#' the data, `get("x")` or `resid(first)`. Each column of a matrix of the data
#' (`d$M <- cbind(a, b)`, then `y ~ M`) has the AME of a variable; a matrix
#' that a function of the formula reads (`log(M)`) has none, with a warning
#' and a note. When a numeric predictor enters the
#' formula through a step (`I(x <= c)`, `x > c`, [cut()], [findInterval()],
#' [ifelse()]), the prediction jumps at the threshold, where the slope is not
#' defined: under `"slope"` its AME cells stay empty, with a warning and a
#' note. `"unit"` gives the effect of one more unit, which is defined unless
#' it takes a row past the last break of `cut()`, and coding the predictor in
#' classes before the fit is the other remedy. A number that the formula reads
#' as classes of its values (`factor(k)`, `haven::as_factor(q)`,
#' `interaction(a, b)`, or `cut(k, 3)` when each class holds one value) has
#' the AME of each value against the reference, as a factor has.
#'
#' A slope is the change of the prediction over a small step around each
#' observed value, 1e-4 times the range of the predictor. For a predictor the
#' formula transforms (`log(x)`, `sqrt(x)`, `1/x`), or that has a few values
#' far from the others, the step is reduced until the slope no longer depends
#' on it. The AME cells stay empty, with a warning and a note, when the
#' prediction does not exist on both sides of an observed value (`sqrt(x)` at
#' 0) or when no step gives a stable slope. They do so at the edge of a domain
#' even when the derivative exists there from one side, as for `I(x^1.5)` at
#' 0. Under `"unit"` and `"sd"`, they stay empty when the increase takes an
#' observation out of the domain (`qlogis(p)` for a proportion).
#'
#' # Term-level tests
#'
#' `r spicy:::.sec_anchor("Term-level tests")`
#' `partial_type` sets the hypothesis of every `partial_*` column
#' (`"partial_f"`, `"partial_chi2"`, `"partial_p"`, `"partial_f2"`,
#' `"partial_eta2"`, `"partial_omega2"` and their intervals). The classes
#' that have such a column are those whose `columns` cell names it in
#' [table_regression_models()]; the test each one takes is on
#' [table_regression_tokens]. Type II is the convention of
#' `car::Anova(type = 2)` that
#' respects marginality. Type III is the default of SPSS UNIANOVA, SAS PROC
#' GLM and `afex`. The numbers `2` and `3` (or `"2"` and `"3"`), as
#' `car::Anova()`, `afex` and `lmerTest` take them, name the same two types.
#'
#' A Type III test depends on how the factors are coded, so it is computed
#' with every unordered factor (character and logical variables included)
#' coded to sum to zero and every ordered factor by orthogonal polynomials,
#' whatever contrasts the model was fitted with: the table shows the
#' coefficients as fitted, and the test is that of `car::Anova(type = 3)` on
#' the model refitted with `contrasts = list(A = "contr.sum", ...)`. For `lm`
#' and the mixed models it is the Wald test of the term's coefficients in
#' that coding (the F over its df for `lm`, the chi-square for the mixed
#' models, under a robust `vcov` too); for `glm`, the likelihood-ratio
#' chi-square or the F of the refit without the term's columns.
#'
#' A model with an aliased coefficient (an empty cell of an interaction) has
#' no Type III test and is refused. So is a factor fitted with a contrast
#' matrix of fewer columns than its levels minus one, a model that does not
#' hold the whole factor. A numeric covariate that interacts with a factor
#' makes the Type III test of that factor a test where the covariate is 0, as
#' in SPSS and SAS: a warning says so, and centering the covariate tests the
#' factor at its mean. Nothing is centered for you. `tidy()` and
#' `output = "long"` carry the type in a `partial_type` column.
#'
#' # Multiple-comparison adjustment
#'
#' `r spicy:::.sec_anchor("Multiple-comparison adjustment")`
#' Adjusting the p-values of all coefficients of a single
#' regression model is **not** the standard convention. Each
#' coefficient tests a distinct hypothesis on a distinct
#' predictor, not the situation multiple-testing procedures were
#' designed for (Rothman 1990; Greenland 2017; see also Gelman,
#' Hill & Yajima 2012). Hence the default `p_adjust = "none"`.
#'
#' Adjustment is appropriate for: mass screening with no prior
#' hypothesis (typically `"BH"` / FDR), pre-registered
#' multi-endpoint confirmatory designs (typically `"holm"`), or
#' when a journal / SAP explicitly requests it.
#'
#' The adjustment runs **before** any `keep` / `drop` filtering,
#' so the family is the model's full coefficient set (intercept
#' and reference rows excluded), not the displayed subset: filtering is
#' a display choice and must not change the inferential family.
#'
#' The adjustment is applied per model and per `estimate_type`: the B,
#' AME, dRMST and dRisk p-values are adjusted independently within their own
#' families. A term-level test (`"partial_f"`, `"partial_chi2"`) counts once
#' per term in its own family, a factor's included. Active adjustments are
#' documented in the footer (method + family size).
#'
#' With the `"p_adj"` column, `p` is unadjusted, `p adj.` adjusted, and the
#' stars follow the adjusted value. `output = "long"` and `tidy()` keep the
#' unadjusted value in `p_unadjusted`, after `p.value`, and the typed view of
#' [as_structured()] in the `col_meta` of the adjusted p column, whether
#' `p_adj` is shown or not.
#'
#' # Names of the terms
#'
#' `r spicy:::.sec_anchor("Names of the terms")`
#' `keep`, `drop`, `order` and `labels` read the names of the model, whatever
#' the language of the table and whatever `labels` displays. The terms of an
#' `rms` fit take the spelling of `lm()`: `"cyl6"` for rms's `"cyl=6"` and
#' `"wt:cyl6"` for `"wt * cyl=6"`. For the names of an `nls()` fit, see
#' [table_regression_nls], and for those of a sample-selection model,
#' [table_regression_tobit].
#'
#' ## Selecting and ordering the rows
#'
#' The intercept and the subordinate blocks (thresholds, random effects) are
#' exempt from `keep`, `drop` and `order`: `show_intercept`,
#' `show_thresholds` and `show_re` govern their display. The smooth terms of
#' a GAM ([table_regression_gam]), the error terms of a sample-selection
#' model ([table_regression_tobit]) and the parameters of an `mlogit` model
#' that are no coefficient of a predictor ([table_regression_multinomial])
#' are not exempt. A model whose categories or
#' equations are column groups (a multinomial or sample-selection model
#' alone, a sample-selection model beside a model of another class) matches
#' its terms without their prefix (`"educ"`, `"cityyes"`); in rows, with it
#' (`"Student: age"`, `"outcome: educ"`).
#'
#' Under `order`, a factor, a term of several columns and an interaction with
#' a factor move whole, header included, to the place of the first pattern
#' that selects one of their rows, and their rows keep their order. The rows
#' are reordered within each block of coefficients that `keep` filters (the
#' coefficients, each component block, the smooth terms, the error terms);
#' the blocks stay in their place. A multinomial model shown in rows groups
#' the categories under each term: the term moves with all of them. A pattern
#' that selects the intercept and nothing else is an error.
#' [tidy.spicy_regression_table()] and `output = "long"` follow the order of
#' the table.
#'
#' ## Labeling the rows
#'
#' The `label` attribute that `labels = TRUE` shows is read off the model
#' frame, or off the data the model was fit on where the model frame lost it.
#' Factor levels and transformed terms (`log(income)`, `poly(age, 2)`) are
#' not variables and keep their names, as do the coefficient rows of
#' `factor_layout = "flat"`. A variable label documents the data file; a
#' published table carries the wording you set in `labels`.
#'
#' In a vector of `labels`, a factor's term names its header (`"sex"`). An
#' interaction's term names its header when a factor enters it and its row
#' otherwise. A term of several columns (`poly(age, 2)`, `splines::ns()`,
#' `splines::bs()`, and rms's `rcs()`, `pol()`, `lsp()`) is a block, as a
#' factor is: a label given to its variable (`"age"`) or to the term
#' (`"poly(age, 2)"`) names the header, and each row keeps the name of its
#' column (`1`, `2`; rms's `age`, `age'`, `age''`) unless a label names its
#' coefficient (`"poly(age, 2)1"`, `"age'"`). The reference level of a factor
#' takes the name its coefficient would have: `c(sexFemale = "Women")`
#' renames the row `Female (ref.)` to `Women (ref.)` when `Female` is the
#' reference, the mark of `reference_label` kept. So does the row of a level
#' whose coefficient has another name (`g1` under `contr.sum()`), which
#' `labels` renames under either name, `g1` or `ga`.
#'
#' With several models, a name is looked up in the terms of all of them and
#' lands on the rows where it exists. The headers of the subordinate blocks
#' (`Random effects`, `Thresholds`, `Zero-inflation`, ...) are set by the
#' package and cannot be relabeled by `labels`.
#'
#' ## Interaction rows
#'
#' `r spicy:::.sec_anchor("Interaction rows")`
#' An interaction row is named from its parts, joined by the multiplication
#' sign: each variable by its label under `labels = TRUE` and by its name
#' otherwise, each factor level as on its own row. An interaction a factor
#' (or a logical or character variable) enters is grouped as a factor is,
#' even with one row: a header names the term ("age", sign, "sex:") and
#' carries the values of the whole term (a partial F or chi-square test, a
#' partial effect size), and each coefficient is a row under it ("age", sign,
#' "Male"). An interaction with an `i()` term of `fixest` or a spline of rms
#' (`rcs()`) is grouped under a header, as the others are. An interaction of
#' numeric variables is one row ("age", sign, "income"). Under
#' `factor_layout = "flat"` there is no header, and each row is named from
#' the coefficient names of its parts (from `age` and `sexMale`).
#'
#' A label given to the term names the header (the row of an interaction of
#' numeric variables, or of a single row under `"flat"`), and a label given
#' to the row wins for that row. Only the display changes: `keep`, `drop`,
#' `order`, [inline()], [tidy.spicy_regression_table()] and `output = "long"`
#' read the coefficient names (`"age:sexMale"`).
#'
#' The sign is the label `label_interaction_sep` of [spicy_labels()], which
#' `options(spicy.labels)` replaces (`" x "` where the sign cannot be shown).
#' The separator is free text, its spaces included: the default has ordinary
#' spaces, so the row is searched and copied without an invisible character,
#' and a no-break space (`"\u00A0"`) on either side keeps a line from
#' breaking there.
#'
#' # Categorical predictors and reference levels
#'
#' `r spicy:::.sec_anchor("Categorical predictors and reference levels")`
#' `factor_layout` and `reference_style` apply to any categorical predictor,
#' that is `factor`, `ordered`, `character`, or `logical` (R coerces the
#' latter two to factors at fit time). `factor_layout` also applies to a term
#' of several columns (`poly()`, `splines::ns()`, `splines::bs()`, rms's
#' `rcs()`, `pol()`, `lsp()`).
#'
#' Under `factor_layout = "grouped"`, the variable name stands on its own
#' header row ending with `:`, and each level follows as an indented sub-row
#' with the bare level name. The header of a term of several columns carries
#' the test of the term and the AME of its variable. Under `"flat"`, there is
#' no header and no indent. The AME of the variable of a term of several
#' columns sits on a row named after the term, above its columns.
#'
#' `reference_style` says where the reference level is exposed:
#'
#' * `"row"`: the NEJM / BMJ clinical convention. `reference_label` controls
#'   the suffix.
#' * `"annotation"`: the row is dropped. Under `factor_layout = "grouped"` the
#'   factor header reads `education: [ref: Lower]`, and that of a model
#'   component names the reference of each of its factors; under
#'   `factor_layout = "flat"` the marker `[vs Lower]` is attached to the first
#'   non-reference dummy of each factor (subsequent dummies inherit the same
#'   reference).
#' * `"footer"`: the row is dropped and the sentence is added to the footer
#'   note. SAS `PROC LOGISTIC` / SPSS "Categorical Variables Codings"
#'   convention. Best for publication-grade dense multi-factor tables.
#' * `"none"`: the row is dropped and no reference information is displayed
#'   anywhere. The user is responsible for stating the reference convention
#'   elsewhere (article text, table caption). Under `factor_layout = "flat"`,
#'   an informational message is emitted to flag the silent omission.
#'
#' Under R's default `contr.poly`, ordered factors have B coefficients named
#' `.L` / `.Q` / `.C` (orthogonal polynomial trends) which have no per-level
#' reference semantics. When `"ame"` is in `show_columns`, however, the AME
#' block is per-level contrasts against `levels()[1]`. A synthetic reference
#' row anchored on `levels()[1]` is therefore emitted so the reader sees the
#' AME baseline explicitly, with the same `reference_style` handling as plain
#' treatment-coded factors. The `[vs <ref>]` annotation in `"annotation"`
#' mode is attached to the first AME row, not to the polynomial-trend rows.
#'
#' The other codings follow what their coefficients measure. When each one
#' compares a level with the same reference, whichever level it is
#' (`contr.treatment(k, base = 2)`, `contr.SAS()`), the rows are those of the
#' levels, and the AME and the survival differences take that reference.
#' Under a sum-to-zero coding (`contr.sum()`), each coefficient compares a
#' level with the mean of the levels and takes the row of that level. The AME
#' and the survival differences share these rows and stay against the first
#' level. The note says so and names the level without a coefficient. `keep`
#' and `drop` go by the name of the coefficient, `g1`, which is also its
#' `term` in `tidy()`; the AME of the level `a` have the term `ga`.
#' Otherwise (`contr.helmert()`) each coefficient is a contrast on a row of its
#' own, which the note says with the name of the coding. The AME and the
#' survival differences are on the rows of the levels, against the first one.
#' So are those of a factor that its term recodes (`interaction(g, h)`), in a
#' block of the factor.
#'
#' # Title and note
#'
#' `r spicy:::.sec_anchor("Title and note")`
#' The standard title is "Linear regression: `<DV>`", "Hierarchical linear
#' regression: `<DV>`", ..., the outcome named by its label in
#' `note_labels`, else in `labels`.
#'
#' The methodological note is one paragraph, in the order of every table of
#' the package:
#'
#' * What the model is: its family, design, scale of the coefficients,
#'   reference categories, ...
#' * The cases a univariable screen fits on.
#' * The inference: VCV type, p-adjust method, ...
#' * The glosses of the blocks.
#' * The sentences of `note_add`.
#' * The abbreviations the column headers and the rows of the fit statistics
#'   and of the random effects show ("AIC = Akaike information criterion"),
#'   defined as the style in force asks (`spicy_style(abbreviations = )`;
#'   under `"jama"` they open the note on a line of their own).
#'
#' Under `stars`, the legend of the stars follows on a line of its own.
#'
#' A `note` you type is printed after the lead-in of the style, which a
#' string opening with a lead-in of its own does not repeat. Multi-line notes
#' are accepted via embedded `"\n"`.
#'
#' # Output formats and broom integration
#'
#' `output` selects the return type:
#' \itemize{
#'   \item `"default"`: a `spicy_regression_table` (`data.frame`
#'     subclass) printed via [spicy_print_table()].
#'   \item `"data.frame"`: the displayed table with its numbers,
#'     [as.data.frame()][as.data.frame.spicy_regression_table] of the
#'     default object: one row per printed row, the key columns
#'     `variable`, `label`, `level` and `.row_role`, then the printed
#'     columns, numeric, each interval split into its two bounds.
#'   \item `"long"`: the long-format tibble, one row per
#'     `(model_id, term, estimate_type)`, with broom's column names.
#'   \item `"tinytable"` / `"gt"` / `"flextable"`: rich-format
#'     HTML / Word / PDF tables (require the corresponding
#'     Suggests package). In a Quarto document, the title of a
#'     `"flextable"` table is set above it, unnumbered, when the block
#'     has no `tbl-cap` option; a `tbl-cap` replaces it. In a PDF, a
#'     `"flextable"` table wider than
#'     the page can be fitted with `flextable::fit_to_width()`. In
#'     Typst, a `"tinytable"` table that has a note and is wider than
#'     the text block narrows its label columns first and never sets
#'     a column narrower than its numbers. As a last resort it
#'     hyphenates its headers, and when even that does not fit it runs
#'     past the right margin, without a warning. A `"tinytable"` table
#'     taller than the page stays in one block and runs off its bottom,
#'     as tinytable sets it by default. To let it continue on the next
#'     page with its header repeated, set
#'     `options(tinytable_typst_multipage = TRUE)` for Typst, or
#'     `options(tinytable_latex_multipage = TRUE,
#'     tinytable_latex_rowhead = 1)` for LaTeX (`rowhead` is the number
#'     of header rows repeated), in the setup chunk of the document.
#'     gt's Word output does not keep the layout of the table: for a
#'     `.docx`, use `"word"`, or `"flextable"` in a document knitted to
#'     Word.
#'   \item `"excel"`: writes to `excel_path` via `openxlsx2::wb_save()`
#'     and returns the path invisibly.
#'   \item `"word"`: writes to `word_path` via
#'     `flextable::save_as_docx()` and returns the path invisibly.
#'   \item `"clipboard"`: copies to the system clipboard via
#'     [clipr::write_clip()].
#' }
#'
#' [broom::tidy()] returns a long tibble with one row per
#' `(model_id, term, estimate_type)` and broom-canonical column
#' names (`estimate`, `std.error`, `conf.low`, `conf.high`,
#' `statistic`, `p.value`). [broom::glance()] returns one row per
#' model with the model-level statistics; `df.residual` is kept
#' numeric so cluster-robust Satterthwaite df is preserved.
#'
#' ## Clipboard and Word files
#'
#' `r spicy:::.sec_anchor("Clipboard and Word files")`
#' The clipboard payload mirrors the Excel layout (title row, spanner row,
#' header, body, footer note) but is plain text: horizontal rules, cell
#' merging, decimal alignment and the monospace font cannot be encoded in
#' delimited text and are therefore absent from the paste. A cell holding the
#' delimiter itself (a label with a comma under `clipboard_delim = ","`, or
#' any number under `decimal_mark = ","`), a double quote or a line break is
#' quoted RFC 4180-style, so the grid survives whatever delimiter you choose.
#'
#' Paste behavior by target:
#'
#' * Excel / Google Sheets: numerics are auto-detected and right-aligned;
#'   text cells stay left-aligned. P-values such as `.005` get re-parsed as
#'   `0.005` by Excel's auto-format. To preserve the APA leading-zero-dropped
#'   display, prefer `output = "excel"`.
#' * Word: the paste is converted to a Word table; all cells start
#'   left-aligned. Apply a Table Style (Insert > Table > Design) for APA-style
#'   borders, and set right-alignment on numeric columns (Layout > Align
#'   Right). For a self-contained Word file with borders and alignment
#'   pre-applied, use `output = "word"` instead.
#'
#' The Word table of `output = "word"` inherits the flextable styling (the
#' font of `flextable::set_flextable_defaults()`, APA borders,
#' decimal-aligned numerics) and adds Word-specific features:
#'
#' * An auto-numbered caption ("Table 1: ...", "Table 2: ...") via Word's
#'   `SEQ` field, so multiple `table_regression()` calls in one document
#'   number consecutively.
#' * A re-printed header row on each page break.
#' * Row split prevention, so a single coefficient row never wraps across two
#'   pages.
#' * An APA-styled note line (`*Note.*` italic prefix per APA Manual 7
#'   §7.14).
#'
#' In R Markdown / Quarto, prefer `output = "flextable"` for embedded use: it
#' returns the flextable object that knits to docx/HTML/PDF natively.
#' `output = "word"` writes a standalone .docx file, suited to scripted
#' exports rather than chunk-level rendering.
#'
#' ## Layout of the intervals and standard errors
#'
#' `r spicy:::.sec_anchor("Layout of the intervals and standard errors")`
#' `ci_layout` applies to `ci`, `ame_ci`, `rmst_ci`, `risk_diff_ci` and the
#' intervals of the partial effect sizes, `se_layout` to `se`, `ame_se`,
#' `rmst_se` and `risk_diff_se`. The two are independent: the cell of the
#' estimate takes what is `"inline"`, and each statistic `"below"` adds its
#' row, the standard error before the interval.
#'
#' * `ci_layout = "split"`: `tinytable`, `gt`, `flextable`, `word`, `excel`,
#'   `clipboard` and `data.frame` have two columns. The console prints the
#'   interval in one column, as under `"joined"`.
#' * `ci_layout = "joined"`: the cell the console prints, its brackets and
#'   separator those of the style (`spicy_style(ci_brackets = , ci_sep = )`).
#'   In `data.frame`, the column is named after the interval (`"95% CI"`).
#' * `"inline"`: in every output, the console included. The header is made of
#'   those of the statistics: `"B [95% CI]"` (`"OR (95% CI)"` under a style
#'   with parentheses), `"B (SE)"`. In `data.frame`, the column is named after
#'   its header. With both arguments `"inline"`, the interval follows the
#'   standard error, `0.52 (0.11) [0.30, 0.74]`.
#' * `"below"`: in the estimate's column, in the console and in `tinytable`,
#'   `gt`, `flextable` and `word`, whose cells are centered and padded with
#'   figure spaces, and in `excel`. The decimal mark of the standard error, or
#'   of the lower bound of the interval, falls under the estimate's, except in
#'   `excel`, which aligns the cells of the column to the right. The note
#'   names the brackets that hold the intervals and says that the standard
#'   errors are in parentheses ("Standard errors in parentheses.").
#'
#' A statistic set `"inline"` or `"below"` whose estimate the table does not
#' show keeps a column, an interval as under `"joined"`, with a warning.
#'
#' The row below an estimate has no label. A model without the term leaves
#' its cell blank, and a reference level, a factor header, a row of
#' `add_rows` and a fit statistic take no such row. The stars of `stars`
#' follow the estimate, never a row below it. A reference level or an aliased
#' coefficient keeps its dash alone, and an undefined SE or interval leaves
#' its place blank. In `data.frame`, the rows below an estimate keep its
#' `variable` and `level`, with an empty `label`, and their `.row_role` is
#' `"below_se"` or `"below_ci"`.
#'
#' The cells of `"joined"` and `"inline"` are text in every output, `excel`
#' and `data.frame` included. So are the rows of `"below"`, but `excel` keeps
#' the estimate above them a number when it carries no stars. For numbers,
#' keep `"split"` and `"column"` or use
#' [tidy()][tidy.spicy_regression_table]. `output = "long"`, `tidy()` and
#' [as_structured()] keep the two bounds as numbers.
#'
#' Under `align = "decimal"`, the left bracket of an interval, the LL decimal
#' point, the comma separator, the UL decimal point and the right bracket are
#' independently aligned across rows. In a cell that holds an estimate with
#' its SE or interval (`"inline"`), each part is aligned down the column, in
#' every output. A statistic on a row of its own (`"below"`) is aligned on
#' the decimal mark of its estimate, in every output but `excel`, which
#' aligns the cells of the column to the right. Under `align = "center"` and
#' `"right"`, the rich outputs align these parts in the same way, as they do
#' those of a `"joined"` interval. The console does not: it sets the parts of
#' an `"inline"` cell one after the other.
#'
#' In every rich output the parentheses and brackets stay against their
#' number, and what a shorter number lacks is filled outside them. In `gt`
#' and `tinytable` (HTML, LaTeX, Typst) the filler is an invisible copy of
#' the missing characters, so that the decimal marks line up in any font.
#' `flextable` fills with figure spaces, as wide as a digit but not as every
#' sign. In `word` (and a `flextable` knitted to Word) a decimal tab lines
#' the marks up, except in a cell that holds more than one statistic
#' (`"inline"`), set to the left with figure spaces.
#'
#' In [table_stack()], a panel laid out otherwise than a `"split"` one gets
#' its own header row and its columns are matched by position, as for any
#' panels whose columns differ.
#'
#' ## Layout of the fit statistics
#'
#' `r spicy:::.sec_anchor("Layout of the fit statistics")`
#' The merged cells of `fit_stats_layout = "merged"` resolve the
#' mixed-precision look of `"first_col"` (an integer `n` row sharing the B
#' column with two-decimal coefficients). In `"first_col"` mode the `B`
#' column aligns the fit-stat values on the decimal mark with its
#' coefficients. In `"merged"` mode the fit-stat values move out of the `B`
#' column, which aligns its coefficients alone, and the merged values of a
#' model align on the decimal mark among themselves, one centered block under
#' the model (Excel centers each number as it is).
#'
#' Under `nested = TRUE` the change rows carry their degrees of freedom
#' (`F-change` prints `7.29 (2, 28)`), which widens the `B` column in the
#' `"first_col"` layout; `"merged"` spans them over the model's columns in
#' the engines that merge.
#'
#' Under `fit_stats_layout = "note"`, the values of each model open the
#' second paragraph of the note as one sentence, named by its model when the
#' table has several. The items of every model take a semicolon as soon as
#' one item holds a comma (a decimal comma, the df of a change test).
#' `glance()` keeps the values.
#'
#' ## Added rows
#'
#' `r spicy:::.sec_anchor("Added rows")`
#' In `output = "data.frame"` and [as_structured()], the rows of `add_rows`
#' have the role `"added"`, their numbers as values and their text as `NA`.
#' The data frame keeps `add_rows` as given in `attr(, "add_rows")`, and the
#' typed view the text in `display_cells`. Excel writes the numbers as
#' numbers.
#'
#' # Global options
#'
#' * **`options(spicy.style = )`**: the journal style applied by
#'   default to every function that takes a `style`
#'   ([spicy_style()] lists them). Takes a theme
#'   name (`"jama"`, `"nejm"`, `"lancet"`, `"annals"`, `"apa"`,
#'   `"aer"`) or a [spicy_style()] object. The style of a report is a
#'   property of the document, so it is set once in the setup chunk;
#'   the `style` argument overrides it per call, and any formatting
#'   argument you type overrides both. `options(spicy.style = NULL)`
#'   restores spicy's own defaults. See [spicy_style()] for the exact
#'   rules each theme encodes and the official document they come
#'   from.
#'
#' * **`options(spicy.note_style = )`**: how the table note is
#'   rendered by the `"tinytable"` engine (every table function).
#'   A note is subordinate to the table it documents, so it is set
#'   one size down, in black: `0.9em` (`\small` in LaTeX), matching
#'   the `"gt"` engine and the 10pt-on-11pt of the Word engine. When
#'   `tinytable::style_tt(fontsize = )` resizes the whole body, the
#'   note takes 0.9 of that size. Two opt-ins:
#'   \itemize{
#'     \item `"none"`: no intervention; the note is rendered
#'       exactly as the receiving document template styles it.
#'     \item any other string: extra arguments for the Typst
#'       `text()` call around the note, appended to the size (e.g.
#'       `options(spicy.note_style = "fill: luma(89)")` for a gray
#'       note). Typst only: the HTML note keeps its size.
#'   }
#'   `options(spicy.note_style = NULL)` restores the default.
#'
#' # Weights
#'
#' No `weights` argument: weights are a property of the fit
#' (extracted via [stats::weights()]). Pass them when fitting:
#' `lm(y ~ x, data = df, weights = w)`. All downstream
#' computations (vcov, AME, standardization, `weighted_nobs`)
#' extract them automatically.
#'
#' The fitting function decides what a weight means, and the table keeps
#' it. In `lm()`, `lmer()` and a `glm()` with an estimated dispersion
#' (Gaussian, Gamma), a weight is a precision: the residual variance of a
#' row is \eqn{\sigma^2 / w}{sigma^2 / w}, and the standard errors count
#' rows. In a binomial `glm()`, it is a number of trials. In a Poisson
#' `glm()`, `MASS::glm.nb()`, `polr()`, `clm()` and `multinom()`, it
#' multiplies the log-likelihood of its row, and an integer weight
#' gives the estimates and standard errors of that many identical rows.
#' Sampling weights have none of these meanings: declare them with
#' `survey::svydesign()` and fit the model with `survey::svyglm()` or
#' `survey::svycoxph()`.
#'
#' # Internationalization
#'
#' Output follows `options(spicy.language)` (see [spicy_labels()]) as it
#' is when the table is built: printed later under another language, the
#' table keeps its own. The
#' column names of `as.data.frame()` and [as_structured()] stay English
#' in every language. Override user-facing strings via
#' `reference_label`, `model_labels`, `outcome_labels`, and
#' `labels`. The title and footer are post-processable via
#' `attr(result, "title")` and `attr(result, "note")`.
#'
#' @param models A fitted model object, or a list of such fits, named or
#'   unnamed. The classes may be mixed. A single fit is read as a list of
#'   one. The supported classes are on the family pages (see
#'   `r spicy:::.sec_link("Pages by model family")`)
#'   and in [table_regression_models()]. Unless `fallback` is
#'   set, a class that is not listed there raises `spicy_unsupported`, and a
#'   subclass that is refused raises `spicy_unsupported_class` (see
#'   `r spicy:::.sec_link("Classes without a table of their own")`).
#'   A model fitted on
#'   multiply imputed data (`with(imp, lm(y ~ x))`) is pooled: see
#'   `r spicy:::.sec_link("Models fitted on imputed data")`.
#'   Raw data with a formula is not accepted: the
#'   table takes fits only.
#' @param vcov The variance estimator of the coefficients: one string for
#'   every model, or a list with one string per model. Default
#'   `"classical"`, the variance of the fit.
#'   * `"HC0"` to `"HC5"`: heteroskedasticity-consistent.
#'   * `"CR0"` to `"CR3"`: cluster-robust, by the clusters of `cluster`.
#'   * `"CR1S"`: the cluster-robust convention of Stata's `regress`, for
#'     `lm`, `ivreg::ivreg()`, `AER::ivreg()` and `plm::plm()` fits.
#'   * `"bootstrap"`: resampling of the rows, or a cluster bootstrap with
#'     `cluster` (`boot_n` replicates).
#'   * `"jackknife"`: leave-one-out, or leave-one-cluster-out with
#'     `cluster`.
#'   * `"kenward-roger"`: linear mixed models fitted by REML with `lmer()`.
#'   * `"nid"`, `"iid"`, `"ker"` and `"rank"`: quantile regression.
#'
#'   With `nested = TRUE`, the change test of each pair uses the same
#'   estimator. The values a model accepts are on its family page (see
#'   `r spicy:::.sec_link("Pages by model family")`)
#'   and in [table_regression_models()]. See
#'   `r spicy:::.sec_link("Inference and standard errors")`.
#' @param cluster The clusters of a cluster-robust variance (`vcov` of
#'   `"CR0"`-`"CR3"`, or a cluster-bootstrap / cluster-jackknife). Default
#'   `NULL` (no clustering). Three accepted forms:
#'   * A formula: `~region`, `~region:year` (recommended).
#'   * A column name, as a string: `"region"`.
#'   * An atomic vector with one value per row the model used:
#'     `df$region`, `interaction(df$region, df$year)`, ...
#'
#'   For several models, pass a list of one form per model (mix-and-match
#'   allowed). A bare unquoted name (`cluster = region`) is not column
#'   selection. What a model accepts is on its family page (see
#'   `r spicy:::.sec_link("Pages by model family")`). See
#'   `r spicy:::.sec_link("How to specify \x60cluster\x60")`.
#' @param ci_level Confidence level for all reported CIs (B, \eqn{\beta}{beta},
#'   AME, partial effect sizes). Default `0.95`.
#' @param boot_n Number of bootstrap replicates when
#'   `vcov = "bootstrap"`, and of the bootstrap of the RMST and
#'   risk-difference columns (for a survey design, see
#'   [table_regression_survey]): a positive whole number, as in
#'   [table_continuous_lm()] and [table_multiresponse()]. Default
#'   `1000L`, the default of [table_continuous_lm()], which computes the
#'   same bootstrap variance. That variance, of a `lm` or `glm` fit, needs
#'   at least 10 valid replicates: a smaller `boot_n` is an error.
#'   Typed in a table that runs no bootstrap, it is ignored with a
#'   warning (class `spicy_ignored_arg`).
#' @param ci_method How the confidence intervals are built. One of:
#'   * `"wald"` (default): `estimate +/- z x SE`, or `t x SE` where the test
#'     is a t.
#'   * `"profile"`: the profile-likelihood interval, for `glm` and ordinal
#'     models.
#'   * `"boot_percentile"`: the equal-tailed percentile interval of the
#'     bootstrap replicates. It requires `vcov = "bootstrap"` for every
#'     model.
#'   * `"hdi"`: the highest-density interval, for Bayesian models.
#'
#'   Under `"profile"` and `"boot_percentile"`, only the CI bounds change:
#'   the estimate, SE, statistic and p-value remain Wald. A method that is
#'   not defined for a model raises `spicy_invalid_input`. The values a model
#'   accepts are on its family page (see
#'   `r spicy:::.sec_link("Pages by model family")`). See
#'   `r spicy:::.sec_link("Confidence intervals")`.
#' @param df The reference distribution of the Wald tests of the table,
#'   to reproduce a table published with other software or under another
#'   convention. `NULL` (default) keeps the test of each class.
#'   * `Inf`: the normal distribution.
#'   * A number of at least 1: the t distribution with that many degrees of
#'     freedom.
#'   * `"clusters"`: the t distribution with `G - 1` df, `G` being the
#'     number of clusters of the variance or of the fit.
#'   * `"residual"`: the t distribution with the residual df of the model.
#'
#'   A list gives one value per model, as for `vcov`, and `NULL` in the
#'   list leaves a model at its default. `df` changes the distribution,
#'   never the standard errors: the p-values and the intervals are
#'   recomputed. A value that a model does not take is an error of class
#'   `spicy_unsupported`. The values a model accepts are on its family page
#'   (see `r spicy:::.sec_link("Pages by model family")`)
#'   and in [table_regression_models()]. See
#'   `r spicy:::.sec_link("Reference distribution of the tests")`.
#' @param standardized The method that gives the standardized coefficients
#'   of the `"beta"` column. One of:
#'   * `"none"` (default): no standardized coefficient.
#'   * `"refit"`: the model refitted on z-scored data.
#'   * `"posthoc"`: the coefficients scaled by the standard deviations.
#'   * `"basic"`: like `"posthoc"`, with the factor dummies scaled by the SD
#'     of their column.
#'   * `"smart"`: continuous numeric inputs scaled by two standard
#'     deviations, binary inputs left unscaled (Gelman 2008).
#'   * `"pseudo"`: fully standardized on the latent outcome, for binomial
#'     `glm` fits (Menard 2011).
#'
#'   A class without standardized coefficients raises
#'   `spicy_unsupported_standardized`. The values a model accepts are on its
#'   family page (see `r spicy:::.sec_link("Pages by model family")`). See
#'   `r spicy:::.sec_link("Standardized coefficients")`.
#' @param exponentiate Logical. `TRUE` shows `B`, the CI bounds and the SE
#'   as ratios, for the links whose exponential is one. Default `FALSE`. The
#'   link decides:
#'   * Logit: `OR`.
#'   * Log: `IRR`, `RR` or `MR` by family, `exp(B)` for the other families.
#'   * Cloglog, binomial and ordinal: `HR`.
#'   * Identity: the fit is left untouched, so mixed `lm` + logit tables
#'     keep working. A `spicy_ignored_arg` warning fires when no model of
#'     the table exponentiates.
#'   * Any other link: an error (`spicy_invalid_input`).
#'
#'   One value per model, in the order of the models, sets it model by
#'   model: `exponentiate = c(FALSE, TRUE)` shows the coefficients of the
#'   first model and the odds ratios of the second.
#'   [table_regression_uv()] and [table_regression_outcomes()] take a single
#'   value. The statistic and the p-value stay on the scale of the link.
#'   The standardized coefficients are exponentiated too, and their header
#'   says so, except those of a Bayesian model.
#'   What a model shows is on its family page (see
#'   `r spicy:::.sec_link("Pages by model family")`)
#'   and in [table_regression_models()]. See
#'   `r spicy:::.sec_link("Exponentiated coefficients")`.
#' @param ame_type `r spicy:::.arg_anchor("ame_type")`
#'   The quantity the AME columns report for a continuous
#'   predictor. One of:
#'   * `"slope"` (default): the average slope dY/dX, the derivative of the
#'     prediction averaged over the observations.
#'   * `"unit"`: the average change in the prediction when the predictor
#'     rises by one unit from each observation's own value.
#'   * `"sd"`: the same for a rise of one standard deviation.
#'
#'   Categorical, logical and 0/1 predictors are contrasts with their
#'   reference level under every value. The table note names the quantity.
#'   Ignored, with a warning, when no AME column is shown. The models that
#'   have an AME are on their family pages (see
#'   `r spicy:::.sec_link("Pages by model family")`) and
#'   in [table_regression_models()]. See
#'   `r spicy:::.sec_link("Average marginal effects")`.
#' @param ame_re What the AME of a mixed model does with the random
#'   effects. One of:
#'   * `"marginal"`: each prediction is averaged over the normal
#'     distribution of the random effects, which gives the
#'     population-averaged effect.
#'   * `"conditional"`: each observation takes the estimated random effects
#'     of its groups, held fixed in the standard errors.
#'   * `"zero"`: every random effect is set to zero, a typical group.
#'
#'   `NULL` (default) takes `"marginal"` for the classes that compute it,
#'   the conditional AME otherwise. A value a model cannot take is an error:
#'   column `ame_re` of [table_regression_models()] gives the values of each
#'   class. The table note names the quantity. Ignored, with a warning, when
#'   no AME column is shown or no model has random effects. See
#'   [table_regression_mixed].
#' @param partial_type The hypothesis of the term-level tests and of the
#'   partial effect sizes built on them, for every `partial_*` column. One
#'   of:
#'   * `"II"` (default), or `2`: a term is tested against the model without
#'     it and without the interactions that contain it. A main effect is
#'     tested as if its interactions were absent.
#'   * `"III"`, or `3`: a term's own coefficients are tested with every other
#'     term kept, its interactions included. A main effect is tested at the
#'     average of the levels of the factors it interacts with.
#'
#'   The two give the same test for a term contained in no interaction. The
#'   note ends the definition of each partial statistic with "(Type II)" or
#'   "(Type III)". Ignored, with a warning, when no partial column is shown.
#'   The partial columns a model accepts are on its family page (see
#'   `r spicy:::.sec_link("Pages by model family")`).
#'   See `r spicy:::.sec_link("Term-level tests")`.
#' @param p_adjust The multiple-comparison adjustment of the coefficient
#'   p-values, applied within each model. One of:
#'   * `"none"` (default): the p-values are not adjusted.
#'   * `"holm"`, `"hochberg"`, `"hommel"`, `"bonferroni"`, `"BH"` (or its
#'     synonym `"fdr"`) and `"BY"`: the methods of [stats::p.adjust()].
#'
#'   The adjusted value replaces the p-value of each column. The `"p_adj"`
#'   column of `show_columns` shows it beside the unadjusted one instead
#'   (`show_columns = c("b", "ci", "p", "p_adj")`), and the stars follow the
#'   adjusted value. The note gives the method and the size of the family.
#'   A family that spans several tables is adjusted by [p_adjust_tables()].
#'   See `r spicy:::.sec_link("Multiple-comparison adjustment")`
#'   for the family and for when an
#'   adjustment is appropriate.
#' @param tau `r spicy:::.arg_anchor("tau")`
#'   Survival models only: the RMST horizon of the `"rmst"`
#'   columns, a positive time or `"minmax"`, with no default. See
#'   [table_regression_survival].
#' @param at_time `r spicy:::.arg_anchor("at_time")`
#'   Survival models only: the landmark time of the
#'   `"risk_diff"` columns, a positive time, with no default. See
#'   [table_regression_survival].
#' @param show_columns Character vector of tokens: the columns shown for
#'   each coefficient, in this order. `NULL` (default) gives `"all_b"` for
#'   one model and `"all_b_compact"` for several.
#'   * Coefficient: `"b"`, `"se"`, `"ci"`, `"t"`, `"p"`, `"p_adj"`, `"df"`,
#'     `"beta"`.
#'   * Marginal effects: `"ame"`, `"ame_se"`, `"ame_ci"`, `"ame_p"`,
#'     `"ame_df"`.
#'   * Test of each term: `"partial_f"`, `"partial_chi2"`, `"partial_p"`.
#'   * Effect size of each term: `"partial_f2"`, `"partial_eta2"`,
#'     `"partial_omega2"`, each with a `_ci` companion.
#'   * Collinearity: `"vif"`.
#'   * Sample: `"n"`, `"n_events"`.
#'   * Variance explained by each fit of a univariable screen of `lm`
#'     fits: `"r2"`, `"adj_r2"`.
#'   * Survival estimands: `"rmst"` and `"risk_diff"`, each with `_se`, `_ci`
#'     and `_p` companions.
#'   * Bayesian models: `"pd"`, `"rhat"`, `"ess_bulk"`, `"ess_tail"`,
#'     `"mcse"`.
#'   * Imputed data: `"fmi"`.
#'   * Presets: `"all_b"`, `"all_b_compact"`, `"all_b_full"`, `"all_beta"`,
#'     `"all_ame"`, `"all_ame_compact"`, `"all_f2"`, `"all_eta2"`,
#'     `"all_omega2"`.
#'   * `"none"`: the fit statistics alone, one column per model.
#'
#'   `"p"` is always the p-value of the coefficient: the AME has `"ame_p"`
#'   and the test of a term `"partial_p"`. Under the default, a `"se"`,
#'   `"ci"` or `"p"` column that no model of the table fills is left out.
#'   Asked for by name, it is shown. Each token is defined on
#'   [table_regression_tokens]. The tokens a model accepts are on its family
#'   page (see `r spicy:::.sec_link("Pages by model family")`).
#' @param column_labels Named character vector, the headers of columns
#'   named by their token of `show_columns`:
#'   `c(b = "OR", ci = "95% CI")`. Each text replaces the header of its
#'   column as typed, in every model of the table, and in the column
#'   names of `output = "data.frame"`; `output = "long"` and `tidy()`
#'   keep their names. The label of `ci` heads the interval, whose bounds
#'   keep "LL" and "UL" in the outputs that head them. The note no longer
#'   defines an abbreviation that only a relabeled header used. A token
#'   the table does not show, and two columns of one model under the same
#'   header, are errors. Default `NULL` (spicy's headers).
#' @param keep Character vector of term names or regexes: only the
#'   coefficient rows whose term name matches at least one pattern are kept.
#'   A term name is that of [stats::coef()], e.g. `"wt"`, `"cyl6"`,
#'   `"factor(cyl)8"`. A pattern is a Perl regular expression, and one
#'   identical to a term name also selects that term as written, with no
#'   escaping (`"log(bili)"`). A column whose name is not a syntactic one
#'   needs no backticks either (`"Weight (kg)"`). A pattern that selects no
#'   term is reported by a warning (`spicy_no_match`), which lists the names
#'   of the terms. The intercept, the thresholds and the
#'   random effects are exempt. Mutually exclusive with `drop`. Filtering is
#'   a display choice: `p_adjust` runs against the full coefficient family
#'   before filtering. Default `NULL` (no filter). See
#'   `r spicy:::.sec_link("Names of the terms")`.
#' @param drop Character vector of regexes. Coefficient rows
#'   matching any pattern are removed, with the exemptions of `keep` and its
#'   warning for a pattern that selects no term.
#'   Mutually exclusive with `keep`. Default `NULL`.
#' @param order Character vector of term names or regexes, matched as in
#'   `keep`, that sets the order of the rows. The terms a pattern selects
#'   come first, in the order of the patterns (a term selected by several
#'   takes the place of the first), then the other terms, in the order of
#'   the model. `intercept_position` places the intercept. `order` runs after
#'   `keep` and `drop` and changes neither. A pattern that selects no term
#'   gives the warning of `keep`. Default `NULL` (the order of the model). See
#'   `r spicy:::.sec_link("Names of the terms")`.
#' @param show_intercept Whether to display the intercept row.
#'   Default `TRUE` (APA convention). Hide via `FALSE`. The row shows
#'   only when a displayed column has a value for it (not in a table of
#'   AME columns alone, for instance).
#' @param show_thresholds Ordinal models only: `TRUE` (default) shows
#'   the cut-points as a `Thresholds` block of rows, `FALSE` gives them
#'   in the note. See [table_regression_ordinal].
#' @param show_components Models with secondary components only (the
#'   `pscl` and `glmmTMB` two-part and dispersion models, `clm` with
#'   `scale =`, the precision sub-model of a `betareg` `y ~ x | z`, the
#'   error terms of a sample-selection model, those and the random
#'   coefficients of an `mlogit` model): `TRUE` (default) shows
#'   the components as labeled blocks of rows, `FALSE` omits them.
#'   See [table_regression_counts], [table_regression_ordinal],
#'   [table_regression_betareg], [table_regression_tobit] and
#'   [table_regression_multinomial].
#' @param intercept_position Where to place the intercept when
#'   shown. `"first"` (default, APA) or `"last"` (Stata-style,
#'   intercept just above the fit-stats footer). Ignored when
#'   `show_intercept = FALSE` (with `spicy_ignored_arg` warning).
#' @param factor_layout `r spicy:::.arg_anchor("factor_layout")`
#'   Layout of the categorical predictors (`factor`,
#'   `ordered`, `character` or `logical`) and of the terms of several
#'   columns (`poly()`, `splines::ns()`, ...). One of:
#'   * `"grouped"` (default): the variable name on a header row
#'     (`education:`), each level on an indented row below. APA convention.
#'   * `"flat"`: one row per non-reference dummy, in the
#'     `<variable><level>` form (`educationUpper`). Econometrics convention.
#'
#'   See `r spicy:::.sec_link("Categorical predictors and reference levels")`.
#' @param reference_style `r spicy:::.arg_anchor("reference_style")`
#'   Where the reference level of a factor is shown.
#'   One of:
#'   * `"row"` (default): on a row of its own, `Female (ref.)`, with
#'     en-dashes in all stat columns.
#'   * `"annotation"`: inline, `education: [ref: Lower]` on the factor header,
#'     or `[vs Lower]` under `factor_layout = "flat"`.
#'   * `"footer"`: in the note,
#'     `Reference categories: education = Lower; sex = Female.`
#'   * `"none"`: nowhere.
#'
#'   See `r spicy:::.sec_link("Categorical predictors and reference levels")`.
#' @param reference_label Suffix shown after the reference level in
#'   `reference_style = "row"` mode. `NULL` (default) prints `"(ref.)"`,
#'   translated under `options(spicy.language = )`; a string you supply
#'   is printed as typed. Ignored by the other three modes, whose fixed
#'   wording follows the language: `[ref: ...]`, `[vs ...]`, and the
#'   footer line `Reference categories: ...`. The suffix follows the
#'   level after a space, unless it opens on `,`, `;` or `:`, which
#'   attach to the level directly: a level such as `T0 (2018)` reads
#'   `T0 (2018) (ref.)`; `reference_label = ", ref."` gives
#'   `T0 (2018), ref.`; `reference_style = "annotation"` moves the
#'   reference out of the row.
#' @param show_fit_stats Character vector of tokens for the model-level rows
#'   below the coefficients, in this order. `NULL` (default) gives the
#'   default rows of each class: column `fit_stats_default` of
#'   [table_regression_models()], and section *Fit statistics* of the family
#'   page (see `r spicy:::.sec_link("Pages by model family")`).
#'   A table that mixes classes, such as
#'   `lm` and `glm` fits, shows the union of their rows, with an en-dash
#'   where a statistic is not defined for a model.
#'
#'   Under `nested = TRUE` the default is extended with the change tokens of
#'   the class (see
#'   `r spicy:::.sec_link("Hierarchical (nested) model comparison")`).
#'   A token you
#'   name must have a value for at least one model of the table, or the call
#'   is refused with an error that names it (a change token also needs
#'   `nested = TRUE`). A token of the default that no model has is left out.
#'   Each token is defined on [table_regression_tokens].
#' @param fit_stats_layout Where the values of the fit statistics (`n`,
#'   `R^2`, `AIC`, ...) sit within the column group of each model. One of:
#'   * `"first_col"` (default): in the first numeric sub-column of the model
#'     (typically `B`), the others left empty. The APA Manual 7 Table 7.15
#'     layout (p. 219).
#'   * `"merged"`: in a single wide cell that merges the numeric sub-columns
#'     of the model, centered under its spanner. Stata `esttab` layout /
#'     *Econometrica* and *AER* journal convention.
#'   * `"note"`: in the note, one sentence per model, "N = 32, R^2 = 0.83,
#'     AIC = 156.7.", and no fit-statistic row in the body. Refused under
#'     `show_columns = "none"`, whose body is the fit statistics.
#'
#'   `excel`, `flextable`, `word` and `tinytable` (in HTML, LaTeX and Typst)
#'   merge the cells. The markdown output of `tinytable`, `gt` (with a
#'   warning), `clipboard` and `default` (console) keep the `"first_col"`
#'   layout. See `r spicy:::.sec_link("Layout of the fit statistics")`.
#' @param ci_layout How a confidence (or credible) interval is set out, for
#'   every interval of the table, those of the partial effect sizes included.
#'   One of:
#'   * `"split"` (default): two columns, `LL` and `UL`, under the label of
#'     the interval. The console prints one column.
#'   * `"joined"`: one column, `[0.98, 1.54]`.
#'   * `"inline"`: in the cell of its estimate, `1.23 [0.98, 1.54]`.
#'   * `"below"`: on a row of its own under its estimate, `[0.98, 1.54]`.
#'
#'   Set on a table that shows no interval, it is ignored with a warning. See
#'   `r spicy:::.sec_link("Layout of the intervals and standard errors")`.
#' @param se_layout How a standard error is set out (`se`, `ame_se`,
#'   `rmst_se`, `risk_diff_se`). One of:
#'   * `"column"` (default): a column of its own.
#'   * `"inline"`: in the cell of its estimate, `0.52 (0.11)`.
#'   * `"below"`: on a row of its own under its estimate, `(0.11)`.
#'
#'   Set on a table that shows no standard error, it is ignored with a
#'   warning. See
#'   `r spicy:::.sec_link("Layout of the intervals and standard errors")`.
#' @param add_rows `NULL` (default) or a data frame of rows to add at the
#'   bottom of the table, above the fit statistics (alone in that block when
#'   they go to the note). The first column holds the label of each row, as
#'   text, then one column per model, in the order of the models. A cell is:
#'   * Text, printed as typed ("Yes", "Clustered by school").
#'   * A number. The numbers of a row print alike: as counts, with the
#'     thousands separator of the style, when all of them are whole, else
#'     with `digits` decimals. For another format, give the number as text
#'     ("2.00"). `Inf`, `-Inf` and `NaN` are refused.
#'   * `NA` or blank text, which leaves the cell empty. A row with no cell is
#'     a subheading ("Fixed effects" above "Region" and "Year") and stays.
#'
#'   Each value sits where a fit statistic of its model sits, and follows
#'   `fit_stats_layout = "merged"`. The rows describe the table, not the
#'   models: `output = "long"`, `tidy()` and `glance()` leave them out. See
#'   `r spicy:::.sec_link("Added rows")` for the other outputs, and
#'   `r spicy:::.sec_link("Stacked layout")`.
#' @param layout How several models are laid out. `"columns"` (default)
#'   sets them side by side, one group of columns per model. `"stacked"`
#'   sets them one under the other, one panel per model: each panel is
#'   the table of that model alone (its default columns, the confidence
#'   interval included, its blocks and fit statistics), opened by a row
#'   with its label, then by an Outcome row where
#'   `r spicy:::.sec_link("Stacked layout")` says.
#'   See `r spicy:::.sec_link("Multi-model semantics")` and [table_stack()],
#'   which stacks tables built separately.
#' @param show_re Mixed models only: `TRUE` (default) renders the
#'   variance components as a `Random effects` block of rows, `FALSE`
#'   suppresses it. See [table_regression_mixed].
#' @param re_scale Mixed models only: `"sd"` (default) or `"variance"`,
#'   the scale of the random-effects rows. See [table_regression_mixed].
#' @param re_columns Mixed models only: the cells of the random-effects
#'   rows that are displayed, a subset of `c("est", "se", "ci")`. See
#'   [table_regression_mixed].
#' @param re_test Mixed models only: `"none"` (default), `"lrt"` or
#'   `"rlrt"`, a per-term test of the variance components. See
#'   [table_regression_mixed].
#' @param re_ci Mixed models only: `"wald"` (default) or `"profile"`,
#'   the intervals of the random-effects rows of `lmer` and `glmer` fits.
#'   See [table_regression_mixed]. `re_scale`, `re_columns`, `re_test`
#'   or `re_ci` set to other than its default on a table where no model
#'   has random effects raises one `spicy_ignored_arg` warning.
#' @param model_labels Per-model labels used as the **column-group
#'   spanner** above each model's sub-columns (console + gt /
#'   flextable / tinytable / Excel / Word renderers). `NULL`
#'   (default) resolves automatically; see
#'   `r spicy:::.sec_link("Multi-model semantics")`
#'   for the full rule. A character vector of length
#'   `length(models)` overrides. Refused (error) for a single
#'   multinomial or sample-selection model: there the column groups
#'   are outcome categories or equations, relabeled via
#'   `outcome_labels` ([table_regression_multinomial],
#'   [table_regression_tobit]).
#' @param outcome_labels The Outcome body row, which names the outcome of
#'   each model under the column headers. One of:
#'   * `NULL` (default): the row is shown when the models do not all have the
#'     same outcome and the column headers are spicy's own (`"Model 1"`,
#'     `"Model 2"`, ...).
#'   * A character vector of length `length(models)`: the row is shown with
#'     those values, a single model included.
#'   * `FALSE`: the row is removed.
#'
#'   For a single multinomial or sample-selection model, the vector gives the
#'   labels of the column groups: the outcome categories
#'   ([table_regression_multinomial]) or the two equations
#'   ([table_regression_tobit]). See `r spicy:::.sec_link("Outcome row")`, and
#'   `r spicy:::.sec_link("Stacked layout")` for the row of each panel.
#' @param stars Significance asterisks. `FALSE` (default; the APA
#'   Manual 7, Section 7.14, p. 204, prefers exact p-values): no stars.
#'   `TRUE`: APA cutoffs `c("*" = 0.05, "**" = 0.01, "***" = 0.001)`. A
#'   named numeric vector specifies custom thresholds, e.g.
#'   `c("+" = 0.10, "*" = 0.05, "**" = 0.01, "***" = 0.001)`.
#'   With `output = "excel"` a marked estimate is written as text
#'   (`"64.63***"` is not a number); the cells with no marker stay
#'   numeric.
#' @param nested Logical. `TRUE` adds the change statistics of each pair of
#'   adjacent models (M2 vs M1, M3 vs M2, ...) as rows. `FALSE` (default) is
#'   a pure side-by-side display. `TRUE` requires identical `nobs` and
#'   identical response variable across all models, listed from the smallest
#'   to the largest: each model must have more parameters than the previous
#'   one, or the table is refused, and a model that drops a term of the
#'   previous one gets a warning. The change test follows `vcov`. The models
#'   that accept `TRUE` are on their family pages (see
#'   `r spicy:::.sec_link("Pages by model family")`). See
#'   `r spicy:::.sec_link("Hierarchical (nested) model comparison")`.
#' @param digits Decimal places for general numeric tokens
#'   (`b`, `beta`, `se`, `ci`, `t`, `f_change`, `lrt_change`, `ame`,
#'   `ame_se`, `weighted_nobs`; the Wald change statistics under a
#'   robust `vcov` follow `f_change`) and for the term-level tests
#'   (`partial_chi2`, `partial_f`) and `vif`. Default `2L`.
#' @param p_digits Decimal places for p-values (`p`, `ame_p`,
#'   `p_change`). APA-strict: leading zero stripped, `<.001` (or
#'   `<.0001` etc. depending on `p_digits`) for small values.
#'   Default `3L`; at least `1L`, as in the descriptive tables. Every
#'   `*_digits` argument is a whole number: a fraction is an error.
#' @param effect_size_digits Decimals for per-coefficient effect
#'   sizes (`partial_f2`, `partial_eta2`, `partial_omega2`) and their
#'   intervals. Default `2L`.
#' @param fit_digits Decimals for variance-explained / model-level
#'   effect-size fit stats (`r2`, `adj_r2`, `r2_change`,
#'   `adj_r2_change`, `omega2`, `f2`, `f2_change`, `sigma`,
#'   `rmse`). Default `2L`.
#' @param ic_digits Decimals for information criteria and deviance
#'   (`AIC`, `AICc`, `BIC`, `deviance`, and their `_change` form).
#'   Default `1L`.
#' @param decimal_mark The decimal mark, a single character: `"."` (the
#'   default) or `","` in most styles; the Lancet style of
#'   [spicy_style()] uses the middle dot. When
#'   `","` is used, the CI bracket separator switches to `"; "`
#'   automatically to avoid `"0,18 [0,07, 0,30]"` ambiguity.
#'   With `output = "excel"`, a cell that shows one number is a number,
#'   under any mark, which shows the decimal separator of the reader's
#'   Excel; the mark applies to the text cells (`<,001`). See
#'   `r spicy:::.sec_link("Excel output", "spicy-package")` in [spicy-package].
#' @param align Alignment of the numeric columns. One of:
#'   * `"decimal"` (default): cells are pre-padded so decimal marks line up
#'     vertically, the two bounds of an interval (`[LL, UL]`) each on its
#'     own.
#'   * `"center"` or `"right"`: the same alignment for every numeric column.
#'
#'   See `r spicy:::.sec_link("Layout of the intervals and standard errors")`
#'   for the cells that hold an SE or an interval.
#' @param padding Non-negative integer giving the extra characters
#'   added to each data column's auto-computed width when the
#'   default `print` method renders the table. Default `0L`
#'   (compact: fits more models in the same console / page width). Use
#'   `2L` (Stata-like) or `4L` for a more spacious look. Headers stay
#'   centered above the data region regardless of padding.
#' @param labels How the variables are named in the table: the outcome
#'   in the title (and above its columns when the models have different
#'   outcomes), a numeric term in its row, and a factor in its header.
#'   Four forms:
#'   * `labels = FALSE` shows the names the model gives them (`bmi`,
#'     `age`, `sex`).
#'   * `labels = TRUE` shows each variable's `label` attribute (as set by
#'     `haven`, `labelled`, or [label_from_names()]) when it is present,
#'     not `NA`, and not empty, and the name otherwise: "Linear
#'     regression: Body mass index", "Age (years)", "Sex:".
#'   * `labels = c(age = "Age (years)", sexMale = "Men")`, a named
#'     character vector, gives the variables and rows it names these
#'     labels. Every other variable follows `options(spicy.var_labels)`:
#'     its name when the option is unset or `FALSE`, its `label`
#'     attribute when it is `TRUE`.
#'   * `labels = var_labels(age = "Age in years")` gives the variables
#'     and rows it names these labels, and every other variable its
#'     `label` attribute, whatever the option says. `var_labels()` alone
#'     is `labels = TRUE`.
#'
#'   The names are model identifiers, not display text: the outcome, the
#'   term labels of [stats::terms()] (`"age"`, `"sex"`, `"age:sex"`) and the
#'   coefficient names (`"(Intercept)"`, `"sexMale"`). A name labels the
#'   rows of its variable or coefficient in every part of the table: the
#'   main block, the components (`Zero-inflation`, `Precision`), the
#'   non-proportional effects of an ordinal model, the linear predictors of
#'   a `vglm()` fit, the random slopes, the smooth terms. A grouping factor
#'   (`"id"`) names its random effects, its `Groups (id)` row and its row
#'   among the `Fixed effects`. The name `tidy()` gives a row of these parts
#'   (`"Zero-inflation::sexMale"`) labels that row alone, and wins.
#'   A name that matches nothing in the table warns (class
#'   `spicy_unknown_name`), with the list of its terms, and is left out, so
#'   one vector can still serve every table of a project. See
#'   `r spicy:::.sec_link("Names of the terms")`
#'   and `r spicy:::.sec_link("Interaction rows")`.
#'
#'   The default reads `options(spicy.var_labels)`, and a `TRUE` or
#'   `FALSE` typed in the call wins over it. Any other value, `NULL`
#'   included, is an error. `note_labels` gives the outcome a shorter label
#'   in the title, and the variables of the note (the weights, the
#'   clusters, the offset) one there.
#' @param title,note Override or suppress the auto-built caption /
#'   methodological footer. Three modes per argument, those `note` has in
#'   every table function:
#'   * `NULL` (default): the package builds the standard caption and a
#'     methodological note. See `r spicy:::.sec_link("Title and note")`.
#'   * `FALSE`: the corresponding banner row is omitted from every output
#'     engine, for `note` the legend of the stars included. Use when the
#'     surrounding manuscript provides its own caption / note.
#'   * A character string (length 1): it replaces the auto-built text. A
#'     `title` is printed verbatim. A `note` replaces the general note and is
#'     printed as typed, the sentences of `note_add` after it. The legend of
#'     the stars stays on its line below, and `note = ""` keeps that legend
#'     alone.
#'
#'   A `note` in `I()` is markup of the output, passed to it unescaped, as in
#'   [table_categorical()]. A `title` in `I()` is still printed as typed.
#'   Validation messages, the spanner row, and the in-body change-stat rows
#'   are *not* affected: they belong to the table structure, not to the
#'   banner.
#' @param output Output type. `"default"` (a printable
#'   `spicy_regression_table`); `"data.frame"` (the displayed table
#'   with its numbers); `"long"` (one row per coefficient, broom's
#'   names); `"tinytable"` / `"gt"` / `"flextable"` (rich-format
#'   tables); `"excel"` (writes to `excel_path`); `"clipboard"`
#'   (copies to system clipboard); `"word"` (writes flextable to
#'   `word_path`). gt's Word output does not keep the layout of the
#'   table: for a `.docx`, use `"word"`, or `"flextable"` in a document
#'   knitted to Word. The coefficient plot is drawn from the default output
#'   only, `plot(table_regression(fit))`: see
#'   [plot()][plot.spicy_regression_table].
#' @param excel_path File path for `output = "excel"`, ending in
#'   `".xlsx"`, in a directory that exists. Default `NULL` (required when
#'   `output = "excel"`). A file already at that path is replaced, unless
#'   `excel_append = TRUE`.
#' @param excel_sheet Sheet name when writing to Excel. `NULL` (the
#'   default) uses `"Regression"`. A name Excel does not accept is an
#'   error, and `excel_append = TRUE` adds the sheet to an existing
#'   workbook (see [table_categorical()]).
#' @param clipboard_delim Field delimiter for `output = "clipboard"`.
#'   Default `"\t"` (tab-separated, pastes cleanly into Excel / Google Sheets
#'   / Word). See
#'   `r spicy:::.sec_link("Clipboard and Word files", "table_regression")`
#'   in [table_regression()].
#' @param word_path File path for `output = "word"`, ending in `".docx"`, in
#'   a directory that exists. Default `NULL` (required when
#'   `output = "word"`). See
#'   `r spicy:::.sec_link("Clipboard and Word files", "table_regression")` in
#'   [table_regression()].
#' @param style A journal style: a theme name (`"jama"`, `"nejm"`,
#'   `"lancet"`, `"annals"`, `"apa"`, `"aer"`), a
#'   [spicy_style()] object, or `NULL` (the default). A style only
#'   changes DEFAULTS: any argument you pass explicitly wins over it.
#'   Set `options(spicy.style = )` for document-wide scope. A theme
#'   covers numeric formatting, the word that opens the note and the
#'   abbreviations the note defines, not full editorial conformity;
#'   `?spicy_style` lists the exact rules each one encodes and the
#'   official document they come from. An unknown name is an error.
#' @param fallback `NULL` (the default), `"broom"` or `"parameters"`. For
#'   a model whose class has no table of its own, the tidier whose output
#'   gives its rows (`broom::tidy()` or `parameters::model_parameters()`);
#'   with `NULL`, such a model is refused. Classes that have a table of
#'   their own ignore it. See
#'   `r spicy:::.sec_link("Classes without a table of their own")`.
#' @inheritParams table_categorical
#'
#' @return A `spicy_regression_table` object (a `data.frame`
#'   subclass with classes `c("spicy_regression_table",
#'   "spicy_table", "data.frame")`) when `output = "default"`.
#'   The result carries rendering attributes (`title`, `note`,
#'   `align`, `padding`) and provenance attributes (`outcome`,
#'   `model_ids`) consumed by the print method and the broom
#'   methods. For other `output` values, returns the
#'   format-specific object: `gt_tbl`, `flextable`, `tinytable`; for
#'   `"data.frame"` the displayed table as a `data.frame` (see
#'   [as.data.frame.spicy_regression_table()]); for `"long"` a `tbl_df`
#'   (`model_id`, `outcome`, `term`, `estimate_type`, `estimate`,
#'   `std.error`, `conf.low`, `conf.high`, `statistic`, `df`,
#'   `df.residual` (the second df of an F test, `NA` elsewhere),
#'   `p.value`, `test_type`, `nobs`, `r.squared`, `adj.r.squared`, ...,
#'   and last `partial_type`, the hypothesis of a partial row's test,
#'   `"II"` or `"III"`, `NA` elsewhere); the file
#'   path, invisibly, for `"excel"` and `"word"`; the table, invisibly,
#'   for `"clipboard"`. The two data frames carry the note as printed in
#'   `attr(x, "note")`. With `layout = "stacked"`, the stacked table of
#'   [table_stack()], whose value is described there.
#'
#' @section Classed conditions:
#' Every error and warning emitted by `table_regression()` carries
#' a classed condition for programmatic dispatch via [tryCatch()]
#' or [withCallingHandlers()]. Errors inherit from `spicy_error`
#' (root); warnings from `spicy_warning`. Specific leaves used by
#' this function include `spicy_invalid_input`,
#' `spicy_invalid_data`, `spicy_unsupported`,
#' `spicy_unsupported_class`, `spicy_unsupported_vcov`, `spicy_unsupported_standardized`,
#' `spicy_missing_pkg`, `spicy_missing_column`,
#' `spicy_ignored_arg`, `spicy_caveat`, `spicy_fallback`. See
#' [`spicy`][spicy::spicy-package] for the full taxonomy.
#'
#' A model whose fitted object records that it did not converge (an
#' iteration limit, a non-zero gradient, a non-positive-definite Hessian,
#' an optimizer's return code) is still tabulated: a footer note says so
#' and a `spicy_nonconvergence` warning, under `spicy_caveat`, is raised
#' once per model. This holds for every class whose object keeps such a
#' verdict; nothing is refitted to find out. `polr()`, `svyolr()`,
#' `multinom()`, `mlogit()`, `zeroinfl()`, `hurdle()` and `flexsurvreg()` can
#' also stop before the maximum of the likelihood and record that they
#' converged, with a calendar year among the predictors for instance. The
#' distance left is computed from the gradient at the estimates. The note and
#' the warning give it when it is over 10% of a standard error: the
#' log-likelihood is then more than 0.005 under its maximum, and a p-value of
#' 0.05 can change by more than 0.01. Center the year, change the unit of a
#' predictor with very large or very small values, or lower the tolerance of
#' the search, and refit.
#'
#' Some fitting functions ignore the `subset` of their call: those of
#' logistf and the two-step fits of sampleSelection (`heckit()`). Such a
#' fit is tabulated as it was fitted, on every row, and a
#' `spicy_ignored_subset` warning, under `spicy_caveat`, is raised once
#' per model. Filter the data before fitting instead.
#'
#' With a `.` in the formula, lme4, plm and `nlme::lme()` also take as
#' predictors the columns of the model frame that the data do not have: a
#' transformed response (`log(y)`), the weights, the offset. A
#' `spicy_caveat` warning names them, once per model. Write the predictors
#' in the formula instead.
#'
#' @seealso
#' [table_regression_models()] for the registry of supported model
#' classes; the pages of the model families listed under
#' `r spicy:::.sec_link("Pages by model family")`;
#' [table_regression_tokens] for the tokens of `show_columns`
#' and `show_fit_stats`. If a
#' class is not listed there, try `table_regression(fit)` anyway:
#' unsupported classes error with a clear message.
#' Other regression-table functions:
#' [table_stack()] to stack regression tables one under the other;
#' [table_continuous_lm()] for one-predictor-by-many-outcomes
#' descriptive tables.
#' Other spicy table functions:
#' [freq()], [cross_tab()], [table_categorical()],
#' [table_continuous()].
#' Underlying machinery:
#' [spicy_print_table()] for ASCII rendering;
#' [build_ascii_table()] for the low-level renderer.
#' Inferential infrastructure (internal):
#' `compute_model_vcov()`, `compute_coef_inference()`,
#' `compute_wald_test()`.
#' broom integration:
#' [broom::tidy()], [broom::glance()].
#' `r spicy:::.sec_anchor("Examples")`
#'
#' @examples
#' # ---- Single-model usage ------------------------------------------
#' fit <- lm(wellbeing_score ~ age + sex + smoking, data = sochealth)
#'
#' # Default APA layout: B / SE / 95% CI / p plus the n / R^2 /
#' # Adj. R^2 fit-stats footer. Factor reference level is annotated
#' # with `(ref.)` and shows an en dash in the statistic columns.
#' table_regression(fit)
#'
#' # The SE and the interval in the cell of the estimate.
#' table_regression(fit, se_layout = "inline", ci_layout = "inline")
#' table_regression(fit, se_layout = "below", ci_layout = "below")
#'
#' \donttest{
#' # Standardized coefficients (beta) injected next to B. "refit"
#' # is the Cohen et al. (2003) refit-on-z-scores convention;
#' # "basic" reproduces the SPSS / Stata regress, beta definition.
#' table_regression(fit, standardized = "refit")
#' }
#'
#' \donttest{
#' # Custom column set: B + AME + AME-specific p-value. Note that
#' # the `p` token always belongs to B, never to AME -- use the
#' # explicit `ame_p` token for AME inference.
#' if (requireNamespace("marginaleffects", quietly = TRUE)) {
#'   table_regression(
#'     fit,
#'     show_columns = c("b", "p", "ame", "ame_ci", "ame_p")
#'   )
#' }
#' }
#'
#' \donttest{
#' # Group-token shortcut: "all_b" + "all_ame" expands to the full
#' # B / AME column families side by side.
#' if (requireNamespace("marginaleffects", quietly = TRUE)) {
#'   table_regression(fit, show_columns = c("all_b", "all_ame"))
#' }
#' }
#'
#' # ---- Cluster-robust variance -------------------------------------
#' # CR2 (Bell-McCaffrey) with Satterthwaite-corrected df is the
#' # recommended default under few clusters. Three forms are accepted
#' # for `cluster`. The formula is preferred: it does not depend on the
#' # name of the data, and takes the cells of two variables
#' # (`~region:year`).
#' \donttest{
#' if (requireNamespace("clubSandwich", quietly = TRUE)) {
#'   table_regression(fit, vcov = "CR2", cluster = ~region)
#' }
#' if (requireNamespace("clubSandwich", quietly = TRUE)) {
#'   table_regression(fit, vcov = "CR2", cluster = "region")
#' }
#' if (requireNamespace("clubSandwich", quietly = TRUE)) {
#'   table_regression(fit, vcov = "CR2", cluster = ~region:age_group)
#' }
#' }
#'
#' # ---- The distribution of other software --------------------------
#' # Stata's `logistic, vce(cluster)` scales the sandwich by G/(G - 1),
#' # the CR1 of clubSandwich, and tests on the normal distribution:
#' # `df = Inf` gives its p-values and intervals. `region` has six levels
#' # only: the example reproduces a convention, and with so few clusters
#' # the default test remains the cautious reading.
#' \donttest{
#' if (requireNamespace("clubSandwich", quietly = TRUE)) {
#'   fit_logit <- glm(smoking ~ age + sex, family = binomial, data = sochealth)
#'   table_regression(
#'     fit_logit,
#'     vcov = "CR1",
#'     cluster = ~region,
#'     df = Inf,
#'     exponentiate = TRUE
#'   )
#' }
#' }
#'
#' \donttest{
#' # ---- Hierarchical (nested) regression ----------------------------
#' # Adds in-table change-statistic rows (Delta R^2 / F-change /
#' # p-change for lm; LRT / p-change for glm) below the fit-stats.
#' # Note: hierarchical comparison requires identical observations
#' # across all models -- prepare a complete-case subset first so
#' # R's listwise deletion does not produce different `nobs` per
#' # model (which the function rejects).
#' sochealth_cc <- na.omit(
#'   sochealth[, c("wellbeing_score", "age", "sex", "smoking")]
#' )
#' m1 <- lm(wellbeing_score ~ age,                  data = sochealth_cc)
#' m2 <- lm(wellbeing_score ~ age + sex,            data = sochealth_cc)
#' m3 <- lm(wellbeing_score ~ age + sex + smoking,  data = sochealth_cc)
#' table_regression(
#'   list("Step 1" = m1, "Step 2" = m2, "Step 3" = m3),
#'   nested = TRUE
#' )
#'
#' # The same comparison by its fit statistics alone.
#' table_regression(
#'   list("Step 1" = m1, "Step 2" = m2, "Step 3" = m3),
#'   show_columns = "none",
#'   nested = TRUE
#' )
#' }
#'
#' \donttest{
#' # ---- Side-by-side variance comparison ----------------------------
#' # Same fit, three vcovs in one wide table. Useful for showing the
#' # sensitivity of inference to the variance assumption.
#' if (requireNamespace("clubSandwich", quietly = TRUE)) {
#'   table_regression(
#'     list("Classical" = fit, "HC3" = fit, "CR2" = fit),
#'     vcov    = list("classical", "HC3", "CR2"),
#'     cluster = list(NULL, NULL, ~region)
#'   )
#' }
#' }
#'
#' # ---- Tidy long format for downstream pipelines -------------------
#' if (requireNamespace("broom", quietly = TRUE)) {
#'   broom::tidy(table_regression(fit))
#' }
#'
#' \dontrun{
#' # ---- Rich-format outputs (require optional Suggests packages) ----
#' table_regression(fit, output = "gt")
#' table_regression(fit, output = "flextable")
#' table_regression(fit, output = "tinytable")
#'
#' # ---- File outputs ------------------------------------------------
#' table_regression(fit, output = "excel",
#'                  excel_path = tempfile(fileext = ".xlsx"))
#' table_regression(fit, output = "word",
#'                  word_path  = tempfile(fileext = ".docx"))
#' table_regression(fit, file = tempfile(fileext = ".tex"))
#'
#' # ---- System clipboard (interactive use) --------------------------
#' table_regression(fit, output = "clipboard")
#' }
#'
#' @references
#' American Psychological Association (2020). *Publication manual of the
#' American Psychological Association* (7th ed.). American Psychological
#' Association. \doi{10.1037/0000165-000}
#'
#' Aiken, L.S. & West, S.G. (1991). *Multiple regression: Testing
#' and interpreting interactions*.
#'
#' Allison, P.D. (2014). Measures of fit for logistic regression.
#' *SAS Global Forum 2014*, Paper 1485-2014. SAS Institute.
#'
#' Barnard, J. & Rubin, D.B. (1999). Small-sample degrees of freedom with
#' multiple imputation. *Biometrika*, 86(4), 948-955.
#' \doi{10.1093/biomet/86.4.948}
#'
#' Cameron, A.C. & Windmeijer, F.A.G. (1997). An R-squared measure of
#' goodness of fit for some common nonlinear regression models.
#' *Journal of Econometrics*, 77(2), 329-342.
#' \doi{10.1016/S0304-4076(96)01818-0}
#'
#' Cohen, J., Cohen, P., West, S.G., & Aiken, L.S. (2003).
#' *Applied multiple regression / correlation analysis for the
#' behavioral sciences* (3rd ed.). Lawrence Erlbaum.
#'
#' Davison, A.C. & Hinkley, D.V. (1997). *Bootstrap methods and
#' their application*. Cambridge University Press.
#'
#' Friedrich, R.J. (1982). In defense of multiplicative terms in
#' multiple regression equations. *American Journal of Political
#' Science*, 26(4), 797-833.
#'
#' Gelman, A. (2008). Scaling regression inputs by dividing by two
#' standard deviations. *Statistics in Medicine*, 27(15), 2865-2873.
#' \doi{10.1002/sim.3107}
#'
#' Gelman, A., Hill, J. & Yajima, M. (2012). Why we (usually) don't have
#' to worry about multiple comparisons. *Journal of Research on
#' Educational Effectiveness*, 5(2), 189-211.
#' \doi{10.1080/19345747.2011.618213}
#'
#' Gelman, A. & Pardoe, I. (2007). Average predictive comparisons for
#' models with nonlinearity, interactions, and variance components.
#' *Sociological Methodology*, 37(1), 23-51.
#' \doi{10.1111/j.1467-9531.2007.00181.x}
#'
#' Greenland, S. (2017). For and against methodologies: Some perspectives
#' on recent causal and statistical inference debates. *European Journal
#' of Epidemiology*, 32(1), 3-20. \doi{10.1007/s10654-017-0230-6}
#'
#' Hemmert, G.A.J., Schons, L.M., Wieseke, J., & Schimmelpfennig, H.
#' (2018). Log-likelihood-based pseudo-\eqn{R^2}{R^2} in logistic
#' regression: Deriving sample-sensitive benchmarks. *Sociological
#' Methods & Research*, 47(3), 507-531. \doi{10.1177/0049124116638107}
#'
#' Hosmer, D.W., Lemeshow, S. & Sturdivant, R.X. (2013). *Applied
#' logistic regression* (3rd ed.). Wiley. \doi{10.1002/9781118548387}
#'
#' Long, J.S. & Freese, J. (2014). *Regression models for categorical
#' dependent variables using Stata* (3rd ed.). Stata Press.
#'
#' Li, K.-H., Raghunathan, T.E. & Rubin, D.B. (1991). Large-sample
#' significance levels from multiply imputed data using moment-based
#' statistics and an F reference distribution. *Journal of the American
#' Statistical Association*, 86(416), 1065-1073.
#' \doi{10.1080/01621459.1991.10475152}
#'
#' McFadden, D. (1974). Conditional logit analysis of qualitative
#' choice behavior. In P. Zarembka (Ed.), *Frontiers in econometrics*
#' (pp. 105-142). Academic Press.
#'
#' Menard, S. (2000). Coefficients of determination for multiple
#' logistic regression analysis. *The American Statistician*, 54(1),
#' 17-24. \doi{10.1080/00031305.2000.10474502}
#'
#' Menard, S. (2004). Six approaches to calculating standardized logistic
#' regression coefficients. *The American Statistician*, 58(3), 218-223.
#' \doi{10.1198/000313004x946}
#'
#' Menard, S. (2011). Standards for standardized logistic regression
#' coefficients. *Social Forces*, 89(4), 1409-1428.
#' \doi{10.1093/sf/89.4.1409}
#'
#' Mize, T.D., Doan, L., & Long, J.S. (2019). A general framework for
#' comparing predictions and marginal effects across models.
#' *Sociological Methodology*, 49(1), 152-189.
#' \doi{10.1177/0081175019852763}
#'
#' Nagelkerke, N.J.D. (1991). A note on a general definition of the
#' coefficient of determination. *Biometrika*, 78(3), 691-692.
#' \doi{10.1093/biomet/78.3.691}
#'
#' Prentice, R.L. & Gloeckler, L.A. (1978). Regression analysis of grouped
#' survival data with application to breast cancer data. *Biometrics*,
#' 34(1), 57. \doi{10.2307/2529588}
#'
#' Reiter, J.P. (2007). Small-sample degrees of freedom for
#' multi-component significance tests with multiple imputation for missing
#' data. *Biometrika*, 94(2), 502-508. \doi{10.1093/biomet/asm028}
#'
#' Rothman, K.J. (1990). No adjustments are needed for multiple
#' comparisons. *Epidemiology*, 1(1), 43-46.
#' \doi{10.1097/00001648-199001000-00010}
#'
#' Rubin, D.B. (1987). *Multiple imputation for nonresponse in surveys*.
#' Wiley. \doi{10.1002/9780470316696}
#'
#' Tjur, T. (2009). Coefficients of determination in logistic
#' regression models -- A new proposal: The coefficient of
#' discrimination. *The American Statistician*, 63(4), 366-372.
#' \doi{10.1198/tast.2009.08210}
#'
#' van Buuren, S. (2018). *Flexible imputation of missing data* (2nd ed.).
#' Chapman and Hall/CRC. \doi{10.1201/9780429492259}
#'
#' van Ginkel, J.R. (2020). Standardized regression coefficients and newly
#' proposed estimators for R^2 in multiply imputed data. *Psychometrika*,
#' 85(1), 185-205. \doi{10.1007/s11336-020-09696-4}
#'
#' van Ginkel, J.R. & Karch, J.D. (2024). A comparison of different
#' measures of the proportion of explained variance in multiply imputed data
#' sets. *British Journal of Mathematical and Statistical Psychology*,
#' 77(3), 672-693. \doi{10.1111/bmsp.12344}
#'
#' Venables, W.N. & Ripley, B.D. (2002). *Modern applied statistics with
#' S* (4th ed.). Springer. \doi{10.1007/978-0-387-21706-2}
#'
#' @inheritSection freq Rounding
#' @export
table_regression <- function(
  models,
  vcov = "classical",
  cluster = NULL,
  ci_level = 0.95,
  ci_method = c("wald", "profile", "boot_percentile", "hdi"),
  df = NULL,
  boot_n = 1000L,
  tau = NULL,
  at_time = NULL,
  standardized = c("none", "refit", "posthoc", "basic", "smart", "pseudo"),
  exponentiate = FALSE,
  ame_type = c("slope", "unit", "sd"),
  ame_re = NULL,
  partial_type = c("II", "III"),
  p_adjust = "none",
  show_columns = NULL,
  column_labels = NULL,
  keep = NULL,
  drop = NULL,
  order = NULL,
  show_intercept = TRUE,
  show_thresholds = TRUE,
  show_components = TRUE,
  intercept_position = c("first", "last"),
  factor_layout = c("grouped", "flat"),
  reference_style = c("row", "annotation", "footer", "none"),
  reference_label = NULL,
  show_fit_stats = NULL,
  fit_stats_layout = c("first_col", "merged", "note"),
  ci_layout = c("split", "joined", "inline", "below"),
  se_layout = c("column", "inline", "below"),
  add_rows = NULL,
  layout = c("columns", "stacked"),
  show_re = TRUE,
  re_scale = c("sd", "variance"),
  re_columns = c("est", "se", "ci"),
  re_test = c("none", "lrt", "rlrt"),
  re_ci = c("wald", "profile"),
  model_labels = NULL,
  outcome_labels = NULL,
  stars = FALSE,
  nested = FALSE,
  digits = 2L,
  p_digits = 3L,
  effect_size_digits = 2L,
  fit_digits = 2L,
  ic_digits = 1L,
  decimal_mark = ".",
  align = c("decimal", "center", "right"),
  padding = 0L,
  labels = getOption("spicy.var_labels", FALSE),
  note_labels = NULL,
  title = NULL,
  note = NULL,
  note_add = NULL,
  note_source = NULL,
  output = c(
    "default",
    "data.frame",
    "long",
    "tinytable",
    "gt",
    "flextable",
    "excel",
    "clipboard",
    "word"
  ),
  excel_path = NULL,
  excel_sheet = NULL,
  excel_append = FALSE,
  clipboard_delim = "\t",
  word_path = NULL,
  word_template = NULL,
  word_append = FALSE,
  file = NULL,
  style = NULL,
  fallback = NULL
) {
  .p_family_enter(parent.frame())
  # A panel of `layout = "stacked"` (R/regression_stacked.R) is told so by
  # the request its driver set for this call; NULL for any other call.
  panel_req <- .reg_panel_take()
  # A journal / locale style only moves DEFAULTS: `.style_begin()`
  # rewrites the formatting formals the caller did NOT type, and pushes
  # the levers that have no formal (p-value banding, interval
  # separator, ...) onto a call-scoped stack popped on exit.
  .style_pushed <- .style_begin(style, match.call(), environment())
  on.exit(.style_end(.style_pushed), add = TRUE)
  # The call the errors of the model frames name (`.with_public_call()`).
  public_call <- sys.call()
  .warnings_close <- .engine_warnings_open()
  on.exit(.warnings_close(), add = TRUE)

  # Capture the cluster expression BEFORE evaluation so we can
  # (a) derive a friendly name for the footer ("clusters by
  # clinic_id" rather than "cluster vector supplied"), and
  # (b) intercept the bare-name NSE form (`cluster = region`)
  # before R's lazy-evaluation step fails with an unhelpful
  # "object 'region' not found" -- emit our migration error
  # pointing at `~region` / `"region"` instead.
  cluster_expr <- substitute(cluster)
  if (
    is.symbol(cluster_expr) &&
      !identical(as.character(cluster_expr), "cluster")
  ) {
    sym <- as.character(cluster_expr)
    # Only complain if R would FAIL to evaluate the symbol --
    # `cluster = region` where `region` is a local variable IS
    # valid (vector form). We check existence in the caller frame.
    exists_local <- exists(sym, envir = parent.frame(), inherits = TRUE)
    if (!exists_local) {
      spicy_abort(
        c(
          sprintf(
            paste0(
              "`cluster = %s`: unquoted bare names are not ",
              "supported."
            ),
            sym
          ),
          "i" = sprintf(
            "Use `cluster = ~%s` (formula) or `cluster = \"%s\"` (string).",
            sym,
            sym
          ),
          "i" = paste0(
            "Bare-name NSE breaks under programmatic use ",
            "(function wrapping, dynamic column choice, ",
            "loops). The formula form also takes the cells of two ",
            "variables: `~region:year`."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
  }

  # Resolve enum args (classed spicy_invalid_input on invalid values)
  standardized <- spicy_match_arg(standardized)
  ame_type <- spicy_match_arg(ame_type)
  if (!is.null(ame_re)) {
    ame_re <- spicy_match_arg(ame_re, .AME_RE_VALUES)
  }
  # The numbers of car::Anova(), afex and lmerTest name the same types.
  partial_type <- .partial_type_numeral(partial_type)
  partial_type <- spicy_match_arg(partial_type)
  ci_method <- spicy_match_arg(ci_method)
  intercept_position <- spicy_match_arg(intercept_position)
  reference_style <- spicy_match_arg(reference_style)
  factor_layout <- spicy_match_arg(factor_layout)
  fit_stats_layout <- spicy_match_arg(fit_stats_layout)
  ci_layout <- spicy_match_arg(ci_layout)
  se_layout <- spicy_match_arg(se_layout)
  layout <- spicy_match_arg(layout)
  align <- spicy_match_arg(align)
  output <- spicy_match_arg(output)
  output <- .output_for_file(file, output)
  # The `labels` contract of the descriptive tables (decision 54), checked
  # by their validator so that the error is the same everywhere, and so
  # is `note_labels`.
  .check_labels_arg(labels)
  .check_note_labels_arg(note_labels)

  # ====================================================================
  # Validation cascade (Q21 -- 6 phases, ~29 steps, fail-fast).
  # Each helper lives in R/regression_validate.R and is called in the
  # documented order. Errors carry classed conditions
  # (spicy_invalid_input / spicy_unsupported); cross-arg semantic
  # warnings (Phase E) carry spicy_caveat or spicy_ignored_arg.
  # ====================================================================

  # Phase A -- input class (steps 1-3)
  .check_fallback_arg(fallback)
  models <- validate_models_input(models, fallback)
  n_models <- length(models)
  # A model fitted on imputed data: its first fit answers every question
  # about the class, the terms and the labels, all of them make its frame
  # (R/regression_pool.R).
  mi <- .mi_unwrap(models)
  # A vglm fit (S4) goes on as a list (R/regression_frame_vgam.R).
  models <- lapply(mi$first, .as_vglm_view)
  # One value for the table or one per model, checked before a stack
  # gives each panel its own.
  validate_exponentiate_arg(exponentiate, n_models)
  # A named vector goes to the models by name (`list(a = m1, b = m2)`).
  exponentiate <- .reg_exponentiate_by_name(exponentiate, names(models))
  validate_add_rows(add_rows, n_models)
  models <- lapply(models, .as_tidied_fit, fallback = fallback)
  models <- lapply(models, .keep_fit_contrasts)
  models <- lapply(models, .name_fit_link)
  # A model outside the scope of its frame (an ordinal or categorical
  # Bayesian fit, a GAM with several linear predictors) is refused before
  # any argument is resolved against it.
  for (m in c(models, unlist(mi$fits, recursive = FALSE))) {
    .engine_warnings_once(
      .with_public_call(.refuse_out_of_scope_model(m), public_call)
    )
  }
  if (!is.null(fallback) && !any(vapply(models, .needs_fallback, logical(1)))) {
    .warn_ignored(
      "fallback",
      "when every model has a table of its own",
      spicy_gather = .reg_gather(panel_req, "fallback", every = TRUE)
    )
  }
  .fallback_refusals(
    models,
    fallback,
    panel_req,
    nested = nested,
    cluster = cluster
  )

  # `show_columns = "none"`: the fit statistics alone, the models in
  # columns. The arguments that reach only the coefficients are said to
  # be ignored, and set back to their defaults so that nothing of them
  # reaches the table, its note or the cost of the call.
  fit_only <- .reg_show_columns_none(show_columns)
  if (fit_only) {
    .reg_fit_only_check(layout, show_fit_stats)
    # The fit statistics are the whole body of such a table: moved to the
    # note, they would leave it empty.
    if (identical(fit_stats_layout, "note")) {
      spicy_abort(
        c(
          "`fit_stats_layout = \"note\"` leaves no row in a table of fit statistics alone (`show_columns = \"none\"`).",
          "i" = "Keep the default layout, or show coefficient columns."
        ),
        class = "spicy_invalid_input"
      )
    }
    for (a in .reg_fit_only_ignored(environment(), names(match.call()))) {
      assign(a, .reg_formal_default(a), envir = environment())
    }
    show_columns <- character(0)
  }

  .mi_refuse_args(
    mi,
    list(
      nested = nested,
      standardized = standardized,
      ci_method = ci_method,
      re_test = re_test[1L],
      re_ci = re_ci[1L],
      vcov = vcov,
      show_columns = show_columns,
      show_fit_stats = show_fit_stats,
      panel = !is.null(panel_req)
    )
  )

  # `layout = "stacked"`: one panel per model, each built by a call of
  # this function on that model alone, then stacked
  # (R/regression_stacked.R). Taken before any argument is resolved per
  # model, so every panel resolves its own.
  if (identical(layout, "stacked")) {
    return(.regression_stacked(
      models,
      Map(
        function(m, f, w) if (is.null(f)) m else w,
        models,
        mi$fits,
        mi$wrapped
      ),
      match.call(),
      environment(),
      public_call,
      cluster_expr
    ))
  }

  # Resolve `cluster` to a list of vectors (one per model) so the
  # rest of the pipeline sees a uniform atomic form. `cluster` may
  # be a formula (`~region`), a string (`"region"`), a vector
  # (`df$region`), a list of any of these (per-model), or NULL.
  # Vectors flow through unchanged; formulas / strings are looked
  # up in `model.frame(fit)`. See `?table_regression` @param
  # cluster for the full spec. A class that refuses `vcov` says so
  # first, before a cluster variable it would not use is looked up.
  if (is.null(panel_req)) {
    validate_vcov_arg(vcov, models)
  }
  # The clusters of a model on imputed data are read in each data set.
  cluster_given <- if (is.list(cluster) && !inherits(cluster, "formula")) {
    cluster
  } else {
    rep(list(cluster), n_models)
  }
  resolved <- .engine_warnings_once(resolve_cluster_arg(cluster, models))
  # As the note names them ("clusters by clinic_id").
  cluster_names <- .cluster_names(cluster, cluster_expr, n_models)
  cluster <- resolved

  # Phase B -- multi-model alignment (steps 4-8). The driver of a stacked
  # table checks the `vcov` and `cluster` of every model, and warns about
  # each in the words of the whole list: its panels do not again.
  validate_nested_alignment(models, nested)
  np <- nested_without_penalized(models, nested, show_fit_stats)
  nested <- np$nested
  show_fit_stats <- np$show_fit_stats
  if (is.null(panel_req)) {
    .engine_warnings_once(validate_cluster_lists(vcov, cluster, models))
  }
  # The `cluster` of a design-based fit has been warned about: it goes no
  # further, resolved or not (resolve_cluster()).
  design_fit <- vapply(models, .is_design_fit, logical(1))
  if (is.list(cluster) && any(design_fit)) {
    cluster[design_fit] <- list(NULL)
  }

  # Multinomial outcome-as-columns gate (single nnet::multinom model,
  # no nested comparison). Computed early because it drives the
  # `show_columns` compaction default below and refuses
  # `model_labels` fail-fast: in this layout the column groups are
  # outcome categories, not models, and their spanners are relabeled
  # via `outcome_labels`. See R/regression_multinom_layout.R.
  # A fit-only table has one column per model, the multinomial one too.
  mn_columns_active <- !fit_only && .multinom_columns_active(models, nested)
  if (mn_columns_active && !is.null(model_labels)) {
    spicy_abort(
      c(
        paste0(
          "`model_labels` does not apply to a single multinomial ",
          "or selection model: the column groups are outcome ",
          "categories or equations, not models."
        ),
        "i" = paste0(
          "Use `outcome_labels` to relabel the column ",
          "groups."
        )
      ),
      class = "spicy_invalid_input"
    )
  }

  # Context-aware `show_columns` default. APA Manual 7 Section 7.16 asks
  # a table of point estimates to include CIs when possible, so a single-model table (the publication
  # workflow) keeps CI in the default ("all_b"). Multi-model tables
  # drop CI to fit the side-by-side layout in a typical console /
  # page width ("all_b_compact"); the multinomial columns layout has
  # the same width pressure (one column set per outcome category) and
  # compacts identically. The user can pass atomic tokens
  # (e.g. `c("b", "se", "ci", "p")`) to restore CI.
  default_columns <- is.null(show_columns)
  if (is.null(show_columns)) {
    is_multi <- is.list(models) &&
      !inherits(models, "lm") &&
      length(models) >= 2L
    show_columns <- if (is_multi || mn_columns_active) {
      "all_b_compact"
    } else {
      "all_b"
    }
  }
  # Phase 7c23 (item d): explicit `"all_b"` / `"all_ame"` group tokens
  # auto-compact in multi-model layouts -- parity with the lm default
  # which already auto-switches NULL -> "all_b_compact" in the branch
  # above. Without this, a user passing `show_columns = "all_ame"` to
  # a 5-model side-by-side table got 4 cells per model (AME + SE + CI
  # + p) for 20 columns total, while the lm equivalent `"all_b"` would
  # auto-drop CI for the same multi-model context.
  is_multi <- is.list(models) && !inherits(models, "lm") && length(models) >= 2L
  if (is_multi || mn_columns_active) {
    if ("all_b" %in% show_columns) {
      show_columns <- sub("^all_b$", "all_b_compact", show_columns)
    }
    if ("all_ame" %in% show_columns) {
      show_columns <- sub("^all_ame$", "all_ame_compact", show_columns)
    }
  }
  # Expand group tokens (`"all_b"`, `"all_ame"`, ...) to atomic
  # tokens before validation; also raises an actionable migration
  # error if a legacy uppercase token (`"B"`, `"AME"`, ...) slips
  # through from < 0.12 code.
  all_bayes_models <- length(models) > 0L &&
    all(vapply(models, inherits, logical(1), c("stanreg", "brmsfit")))
  show_columns <- expand_show_columns(show_columns, bayesian = all_bayes_models)

  # Phase C -- vocabulary tokens (steps 9-12). validate_show_columns
  # also rejects "beta" combined with `standardized = "none"` (Q3).
  if (!fit_only) {
    validate_show_columns(show_columns, standardized)
  }
  validate_show_fit_stats(show_fit_stats)
  .reg_refuse_estimand_class(models, show_columns, panel_req)
  # Survival estimand horizons: the horizon defines the estimand, so
  # it is explicit and mandatory -- and refused when unused.
  validate_estimand_horizons(show_columns, tau, at_time, models = models)
  # `ame_type` defines the AME columns; a table without one reaches nothing.
  if (
    !identical(ame_type, "slope") &&
      !any(.AME_COLUMN_TOKENS %in% show_columns)
  ) {
    .warn_ignored(
      "ame_type",
      "when no AME column is shown",
      spicy_gather = .reg_gather(panel_req, "ame_type")
    )
  }
  # `ame_re` defines the AME of a mixed model: a table without an AME
  # column, or without a model with random effects, reaches nothing. A
  # value a mixed model cannot take is refused here, in the name of the
  # model.
  if (!is.null(ame_re)) {
    if (!any(.AME_COLUMN_TOKENS %in% show_columns)) {
      .warn_ignored(
        "ame_re",
        "when no AME column is shown",
        spicy_gather = .reg_gather(panel_req, "ame_re")
      )
      ame_re <- NULL
    } else if (
      !any(vapply(
        models,
        function(m) inherits(m, "spicy_screen") || .ame_re_has_re(m),
        logical(1)
      ))
    ) {
      .warn_ignored(
        "ame_re",
        "when no model has random effects",
        spicy_gather = .reg_gather(panel_req, "ame_re")
      )
      ame_re <- NULL
    } else {
      for (m in models) {
        .ame_re_resolve(m, ame_re)
      }
    }
  }
  # `partial_type` defines the term-level tests and the partial effect
  # sizes; a table without one reaches nothing.
  if (
    !identical(partial_type, "II") &&
      !any(.PARTIAL_ES_TOKENS %in% show_columns)
  ) {
    .warn_ignored(
      "partial_type",
      "when no partial column is shown (`\"partial_f\"`, `\"partial_chi2\"`, `\"partial_eta2\"`, ...)",
      spicy_gather = .reg_gather(panel_req, "partial_type")
    )
  }
  # Phase 7c23 (item a): coerce `FALSE` to `character(0)` so the
  # downstream class-aware default branch (line ~ 996) treats the
  # explicit "suppress" as "no tokens to inject", instead of leaving
  # FALSE in the path and tripping `inherits(show_fit_stats, "character")`
  # checks further down.
  if (isFALSE(show_fit_stats)) {
    show_fit_stats <- character(0)
  }
  # Q3 -- auto-inject "beta" right after "B" when standardized != "none"
  # AND beta is not already requested. Done after validation so the
  # reject-beta-without-method branch fires before the orchestrator
  # mutates the user's show_columns.
  if (!identical(standardized, "none") && !"beta" %in% show_columns) {
    b_idx <- which(show_columns == "b")
    show_columns <- if (length(b_idx)) {
      append(show_columns, "beta", after = b_idx[1])
    } else {
      c(show_columns, "beta")
    }
  }
  # `column_labels`, against the tokens the table shows.
  validate_column_labels(column_labels, show_columns)

  # show_fit_stats class-aware default: when NULL, pick the
  # appropriate token set per model class. Mixed lm + glm sets
  # union both groups; the renderer's "skip token absent from
  # fit_stats schema" branch handles the per-row NA gracefully.
  # When `nested = TRUE`, change-stat tokens (`r2_change` / `f_change`
  # / `p_change` for lm; `lrt_change` / `p_change` for glm) are
  # injected RIGHT AFTER `r2` / `adj_r2` / `AIC` so the table reads
  # "n / R^2 / Adj. R^2 / DeltaR^2 / F-change / p", as the DeltaR^2 row
  # follows R^2 in APA Table 7.15 (p. 219).
  user_set_fit_stats <- !is.null(show_fit_stats)
  # The tokens the call names: each one must give a row for some model
  # of the table (`.reg_check_requested_rows()`). A default token
  # without a value is skipped, as before.
  requested_fit_stats <- if (user_set_fit_stats) show_fit_stats
  if (!user_set_fit_stats) {
    # Bayesian fits inherit from lm / glm (stanreg subclasses both), but
    # their defaults are their own: no likelihood-based information
    # criteria, no classical or pseudo R^2 -- nobs only. Exclude them
    # from the frequentist class buckets so the glm branch does not
    # inject AIC / pseudo-R^2 tokens the Bayesian gate would refuse.
    is_bayes <- vapply(models, inherits, logical(1), c("stanreg", "brmsfit"))
    # GEE fits inherit from glm but are quasi-likelihood: the glm
    # defaults (pseudo-R^2, AIC) are undefined for them and would be
    # refused by the class-aware token gate. Their own branch below
    # reports the cluster structure instead.
    is_gee <- vapply(models, inherits, logical(1), "geeglm")
    # Survey-design fits inherit "glm" (svyglm) or "coxph" (svycoxph),
    # and the sets those branches inject are wrong for them: there is no
    # likelihood, so the pseudo-R^2 pair and the Cox AIC name statistics
    # that do not exist. EXCLUDED from the predicates rather than
    # answered before them -- the branches below are independent
    # predicates that CONCATENATE, so an earlier one removes nothing.
    # Same idiom as is_bayes / is_gee.
    is_design <- vapply(models, .is_design_fit, logical(1))
    # A robust glm (robustbase::glmrob) inherits "glm" but has no deviance
    # or likelihood: n alone, from its own branch below.
    is_glmrob <- vapply(models, inherits, logical(1), "glmrob")
    is_glm_default <- vapply(models, inherits, logical(1), "glm") &
      !is_glmrob &
      !is_bayes &
      !is_gee &
      !is_design
    any_glm <- any(is_glm_default)
    # The OLS bucket: fits whose CLASSICAL R-squared pair is defined.
    # lm_robust belongs in it -- it is a linear regression with a
    # robust variance, and its R-squared is the same statistic as an
    # lm's, so a default table without it was a hole. iv_robust (a
    # disjoint class, not a subclass) stays out: the 2SLS R-squared is
    # not the classical one, which is why its frame declares
    # supports$classical_r2 = FALSE.
    any_lm_only <- any(
      vapply(
        models,
        function(f) {
          (inherits(f, "lm") && !inherits(f, c("glm", "mblogit"))) ||
            inherits(f, "lm_robust")
        },
        logical(1)
      ) &
        !is_bayes
    )
    # Phase 7c9a: mixed-effects class-aware default. lmer / glmer /
    # glmmTMB / lme get nobs + Nakagawa marginal/conditional R^2 + AIC
    # + BIC. classical R^2 is not defined, and the two R^2 of Nakagawa
    # are the standard publication statistic for mixed models (Nakagawa
    # & Schielzeth 2013; widely required by APA / journal templates).
    any_mixed <- any(vapply(
      models,
      function(f) {
        inherits(f, c("merMod", "lmerModLmerTest", "glmmTMB", "lme", "clmm"))
      },
      logical(1)
    ))
    # Ordinal cumulative-link (polr / clm): nobs + McFadden's R^2 (the
    # pseudo-R^2 of Stata's ologit header) + AIC.
    any_ordinal <- any(vapply(
      models,
      function(f) {
        inherits(f, c("polr", "clm"))
      },
      logical(1)
    ))
    show_fit_stats <- character(0)
    if (any_lm_only) {
      show_fit_stats <- c(show_fit_stats, "nobs", "r2", "adj_r2")
    }
    # The R-squared rows of a glm follow its family
    # (`.glm_default_r2_tokens()`, dev/decisions/2026-11-14-pseudo-r2-defaults.md).
    if (any_glm) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only) "nobs",
        .glm_default_r2_tokens(models[is_glm_default]),
        "aic"
      )
    }
    if (any_mixed) {
      # n_groups + icc render as fit-stat ROWS (aligned per model), like
      # sjPlot / modelsummary -- not footer prose. ICC is blank when not
      # computable (random slopes, multiple grouping factors, non-Gaussian
      # without a link-scale formula).
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm) "nobs",
        "n_groups",
        "icc",
        "r2_marginal",
        "r2_conditional",
        "aic",
        "bic"
      )
    }
    if (any_ordinal) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm && !any_mixed) "nobs",
        "pseudo_r2_mcfadden",
        "aic"
      )
    }
    # GEE (geepack::geeglm): quasi-likelihood, so no R^2 / AIC family.
    # The field convention reports the sample and its cluster
    # structure (Stata's xtgee header: obs, groups, obs per group):
    # n, one "Groups (<id>)" row per grouping variable, and the largest
    # cluster. QIC / QICu and the scale parameter stay opt-in.
    if (any(is_gee)) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm && !any_mixed && !any_ordinal) "nobs",
        "n_groups",
        "max_cluster_size"
      )
    }
    # mmrm: n, the subjects, AIC and BIC, the mixed default without the
    # R-squared and ICC rows, which a covariance structure without random
    # effects does not define.
    if (any(vapply(models, inherits, logical(1), "mmrm"))) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!"nobs" %in% show_fit_stats) "nobs",
        "n_groups",
        "aic",
        "bic"
      )
    }
    if (any(is_bayes)) {
      # Bayesian default: n + the posterior-median Bayesian R^2 --
      # the R^2 every other family's default carries, in its
      # draws-based form (Gelman et al. 2019). elpd_loo / looic stay
      # opt-in (~2 s of PSIS-LOO per model). In a MIXED table the
      # frequentist models simply render a blank r2_bayes cell,
      # mirroring how "r2" is blank for the Bayesian side -- silently
      # dropping the Bayesian model's default R^2 would contradict
      # the never-silently-wrong policy.
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm) "nobs",
        "r2_bayes"
      )
    }
    # multinom and mblogit (the same model): McFadden's R^2, as the other
    # categorical families (dev/fit_stats_by_class.md). Its null model is
    # intercept-only, whose log-likelihood has a closed form.
    any_multinom <- any(vapply(
      models,
      function(f) {
        inherits(f, c("multinom", "mblogit")) || .vglm_has_pseudo_r2(f)
      },
      logical(1)
    ))
    if (any_multinom) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm && !any_mixed && !any_ordinal) "nobs",
        "pseudo_r2_mcfadden",
        "aic"
      )
    }
    # Cox proportional hazards (survival::coxph and rms::cph, which
    # inherits from it): the field convention reports n AND the number
    # of events (EpiRHandbook survival chapter; Stata stcox header).
    # n_events is NA outside the coxph frame, and the renderer skips
    # the row when no model carries a value.
    any_coxph <- any(
      vapply(models, inherits, logical(1), "coxph") & !is_design
    )
    if (any_coxph) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm && !any_mixed && !any_ordinal) "nobs",
        "n_events",
        "aic"
      )
    }
    # fixest: the field convention leads with the absorbed-FE
    # disclosure (etable, modelsummary and esttab all default it on),
    # then n, R2 and the FE-partialled within R2 (feols; both rows
    # auto-drop as all-NA for a GLM, which carries the R2 of the same
    # glm() instead: McFadden's or, for a continuous family, the
    # deviance one) and AIC. The second stage of an IV feols
    # leaves the two R2 and AIC out, as ivreg and iv_robust do: the
    # 2SLS R-squared is not the classical one, and 2SLS is not a
    # likelihood fit.
    is_fixest <- vapply(models, inherits, logical(1), "fixest")
    any_fixest <- any(is_fixest)
    any_fixest_not_iv <- any(vapply(
      models,
      function(m) {
        inherits(m, "fixest") && !.fixest_is_iv_second_stage(m)
      },
      logical(1)
    ))
    if (any_fixest) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!any_lm_only && !any_glm && !any_mixed && !any_ordinal) "nobs",
        if (any_fixest_not_iv) c("r2", "within_r2"),
        .glm_default_r2_tokens(models[is_fixest]),
        if (any_fixest_not_iv) "aic"
      )
    }
    # Panel models (plm): n and the groups of the panel, then the
    # R-squared each estimator is reported with (Stata's xtreg header):
    # the R-squared of the regression it fits for a pooling,
    # first-difference or between model, the within R-squared for a
    # within model, the overall one for a random-effects model, beside
    # its ICC (Stata's rho). An instrumented model has none of the first
    # three (dev/decisions/2026-12-17-plm.md, D9).
    plm_kind <- unlist(lapply(models, function(m) {
      if (inherits(m, "plm")) {
        if (.plm_is_iv(m)) "iv" else .plm_model(m)
      }
    }))
    if (length(plm_kind)) {
      show_fit_stats <- c(
        show_fit_stats,
        if (!"nobs" %in% show_fit_stats) "nobs",
        "n_groups",
        if (any(plm_kind %in% c("pooling", "fd", "between"))) {
          c("r2", "adj_r2")
        },
        if ("within" %in% plm_kind) "within_r2",
        if ("random" %in% plm_kind) c("overall_r2", "icc")
      )
      # The groups right after n, as in the header of Stata's xtreg,
      # whichever branch queued n.
      rest <- setdiff(unique(show_fit_stats), "n_groups")
      show_fit_stats <- append(rest, "n_groups", after = match("nobs", rest))
    }
    # Survey-design fits: the observed count AND the population it
    # describes, because a table that shows one `n` under a design does
    # not say which of the two it is -- the twins' header has said both
    # since decision 28 ("N = 200 (weighted 6194)"). A design-based Cox
    # adds the event count, the field convention beside a survival
    # estimate; a design-based glm adds the design AIC of Lumley &
    # Scott, the only information criterion published for that class.
    # The other two design classes carry NA there, and an all-NA row is
    # dropped by the renderer.
    if (any(is_design)) {
      show_fit_stats <- unique(c(
        show_fit_stats,
        "nobs",
        "weighted_nobs",
        if (any(vapply(models, inherits, logical(1), "coxph") & is_design)) {
          "n_events"
        },
        if (any(vapply(models, inherits, logical(1), "glm") & is_design)) {
          "aic"
        }
      ))
      # The two counts are read together, so they are printed together:
      # in a MIXED table a co-model's branch has already queued its own
      # statistics, and appending would strand "Weighted n" below them.
      rest <- show_fit_stats[show_fit_stats != "weighted_nobs"]
      show_fit_stats <- append(
        rest,
        "weighted_nobs",
        after = match("nobs", rest)
      )
    }
    # robustbase: an lmrob fit shows n and its robust R-squared pair
    # (Renaud & Victoria-Feser 2010, read from summary()), a glmrob fit n
    # alone -- no deviance, likelihood or pseudo-R-squared exists for it.
    any_lmrob <- any(vapply(models, inherits, logical(1), "lmrob"))
    if (any_lmrob || any(is_glmrob)) {
      show_fit_stats <- c(
        show_fit_stats,
        "nobs",
        if (any_lmrob) c("r2_robust", "adj_r2_robust")
      )
    }
    # Universal safety net: a class matched by none of the branches above
    # (betareg, survreg, mlogit, nls, pscl, flexsurvreg, ...) still gets
    # N + AIC, so no fit ever renders a blank model-fit block. nobs / AIC
    # are defined for essentially every likelihood fit; an absent token is
    # skipped per row.
    if (length(show_fit_stats) == 0L) {
      show_fit_stats <- c("nobs", "aic")
    }
    show_fit_stats <- unique(show_fit_stats)
    # The dispersion or precision parameter a model estimates (theta,
    # delta, phi, nu, the sigma of a Gaussian tobit): a default row right
    # after the counts, before the measures of fit
    # (.default_dispersion_tokens()).
    disp_tokens <- .default_dispersion_tokens(models, show_columns)
    if (length(disp_tokens) > 0L) {
      at <- match("nobs", show_fit_stats, nomatch = 0L)
      while (
        at < length(show_fit_stats) &&
          show_fit_stats[at + 1L] %in% c("weighted_nobs", "n_groups")
      ) {
        at <- at + 1L
      }
      show_fit_stats <- append(show_fit_stats, disp_tokens, after = at)
    }
    # The Fixed effects block renders at the TOP of the fit block
    # (etable / journal placement), so the token must lead the vector
    # even when an lm arm contributed first in a mixed table. An
    # estimatr fit built with `fixed_effects =` absorbs factors the
    # same way and discloses them the same way.
    if (any(vapply(models, absorbs_fixed_effects, logical(1)))) {
      show_fit_stats <- unique(c("fixed_effects", show_fit_stats))
    }
    if (isTRUE(nested) && length(models) >= 2L) {
      show_fit_stats <- c(show_fit_stats, default_nested_tokens(models))
    } else if (!is.null(panel_req$nested)) {
      # A panel of a nested stack: the change tokens of its hierarchy.
      show_fit_stats <- c(show_fit_stats, panel_req$nested$tokens)
    }
  }

  # Class-aware token compatibility -- variance-explained tokens are
  # rejected on glm with a hint to the partial_chi2 / partial_f /
  # pseudo_r2_* substitutes; pseudo_r2_* is rejected on lm, and each
  # term-level test of the glm family where the other one is the test
  # (partial_f where the dispersion is estimated). The check runs on
  # the resolved (class-aware default OR user-supplied) vector.
  .fallback_refusals(
    models,
    fallback,
    panel_req,
    exponentiate = exponentiate,
    show_columns = show_columns,
    fit_stats = requested_fit_stats
  )
  validate_class_appropriate_tokens(
    models,
    show_columns,
    show_fit_stats,
    pooled = mi$pooled,
    vcov = vcov
  )
  .check_vif_token(models, show_columns, mi$pooled, panel_req)
  # `partial_type = "III"`: a model with an aliased coefficient is refused,
  # and a factor that interacts with a numeric covariate is said to be
  # tested where the covariate is 0.
  .check_partial_type(models, show_columns, partial_type, panel_req, mi$pooled)

  # Bayesian fits and ci_method. The posterior interval is the only
  # interval a posterior has: `"hdi"` is the Bayesian-only opt-in
  # (highest-density interval, the Kruschke-school convention; the
  # equal-tailed interval stays the default), while `"profile"` and
  # `"boot_percentile"` are likelihood / resampling constructions with
  # no posterior analog -- both are refused HERE with the Bayesian
  # alternative, not routed into a downstream generic error.
  is_bayes_ci <- vapply(models, inherits, logical(1), c("stanreg", "brmsfit"))
  if (identical(ci_method, "hdi") && !all(is_bayes_ci)) {
    offending <- .fit_class(models[[which(!is_bayes_ci)[1]]])
    spicy_abort(
      c(
        paste0(
          "`ci_method = \"hdi\"` is defined only for Bayesian ",
          "fits (`stanreg` / `brmsfit`)."
        ),
        "x" = sprintf(
          paste0(
            "`%s` has no posterior draws to take a ",
            "highest-density interval of."
          ),
          offending
        ),
        "i" = paste0(
          "Frequentist fits use `ci_method = \"wald\"` ",
          "(default), `\"profile\"`, or `\"boot_percentile\"`."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  if (ci_method %in% c("profile", "boot_percentile") && any(is_bayes_ci)) {
    spicy_abort(
      c(
        sprintf(
          "`ci_method = \"%s\"` is not defined for Bayesian fits.",
          ci_method
        ),
        "i" = paste0(
          "A posterior has no profile likelihood or bootstrap ",
          "replicates; the credible interval is computed from ",
          "the posterior draws."
        ),
        "i" = paste0(
          "Use the default equal-tailed credible interval, ",
          "or `ci_method = \"hdi\"` for the highest-density ",
          "interval."
        )
      ),
      class = "spicy_invalid_input"
    )
  }

  # `ci_method = "profile"` is available for glm and ordinal (polr / clm),
  # which have a genuine profile-likelihood CI (confint.glm / confint.polr /
  # confint.clm). It is rejected for lm, where Wald CIs are exact under the
  # normal-error assumption so a profile path would just be Wald with extra
  # cost. Every other class is refused here, by the class of its fit.
  if (identical(ci_method, "profile")) {
    # Profile-likelihood CIs are genuine only where confint() profiles the
    # coefficients: plain `glm` (MASS::confint.glm), `polr` (confint.polr) and
    # `clm` (confint.clm). class(f)[1] pins the PLAIN glm and excludes glm
    # subclasses whose confint() is not profile (svyglm design-based, gam).
    # Any other class is rejected rather than silently returning Wald.
    # A univariable screen is judged by the fits it wraps.
    profile_fits <- unlist(
      lapply(models, function(m) {
        if (inherits(m, "spicy_screen")) m$fits else list(m)
      }),
      recursive = FALSE
    )
    supports_profile <- vapply(
      profile_fits,
      function(f) {
        .fit_class(f) %in% c("glm", "polr", "clm", "vglm")
      },
      logical(1)
    )
    if (!all(supports_profile)) {
      off_fit <- profile_fits[[which(!supports_profile)[1]]]
      offending <- .fit_class(off_fit)
      # The other variances this fit takes, read from the registry: a
      # class with the classical variance alone (rlm, lmrob, mmrm) is
      # offered nothing else.
      other_vcov <- setdiff(.vcov_cited(off_fit)$values, "classical")
      spicy_abort(
        c(
          sprintf(
            "`ci_method = \"profile\"` is not available for `%s` fits.",
            offending
          ),
          "x" = paste0(
            "This class has no profile-likelihood interval; its CIs ",
            "would silently fall back to Wald."
          ),
          "i" = if (length(other_vcov) > 0L) {
            sprintf(
              paste0(
                "Use `ci_method = \"wald\"` (default), with the classical ",
                "variance or another `vcov` this fit takes: %s."
              ),
              .fmt_and(.quote_val(other_vcov), conj = "or")
            )
          } else {
            "Use `ci_method = \"wald\"` (default)."
          }
        ),
        class = "spicy_invalid_input"
      )
    }

    # Profile CIs are model-based likelihood quantities; a robust or
    # resampling vcov takes precedence (its Wald CIs are used). The frame
    # methods (lm / glm / polr / clm) resolve the request themselves --
    # this is the single consolidated disclosure of that override.
    vlist <- if (is.list(vcov)) vcov else rep(list(vcov), length(models))
    overridden <- vapply(
      vlist,
      function(v) {
        !.is_model_vcov(v)
      },
      logical(1)
    )
    if (any(overridden)) {
      mod_labels <- .model_display_names(models, panel_req)
      msg <- function(it) {
        c(
          paste0(
            "`ci_method = \"profile\"` is ignored under a robust or ",
            "resampling `vcov`: ",
            paste(it$names, collapse = ", "),
            "."
          ),
          "i" = paste0(
            "Profile CIs are model-based likelihood quantities; the ",
            "requested `vcov` takes precedence and its Wald CIs are ",
            "reported (the footer names the estimator)."
          )
        )
      }
      items <- list(names = mod_labels[overridden])
      spicy_warn(
        msg(items),
        class = "spicy_ignored_arg",
        spicy_gather = .reg_gather(panel_req, "ci_profile", items, msg)
      )
    }
  }

  # `ci_method = "boot_percentile"` is a CI-only refinement of the
  # bootstrap: equal-tailed percentile intervals of the SAME replicates
  # that produced the bootstrap covariance (boot::boot.ci type = "perc"
  # convention). It therefore requires vcov = "bootstrap" for every
  # model (jackknife has no replicate distribution to take quantiles
  # of), and is not defined for standardized betas (their CIs rescale
  # the raw Wald machinery, not the replicates).
  if (identical(ci_method, "boot_percentile")) {
    vlist <- if (is.list(vcov)) vcov else rep(list(vcov), length(models))
    all_boot <- all(vapply(
      vlist,
      function(v) {
        is.character(v) && length(v) == 1L && identical(v, "bootstrap")
      },
      logical(1)
    ))
    if (!all_boot) {
      spicy_abort(
        c(
          paste0(
            "`ci_method = \"boot_percentile\"` requires ",
            "`vcov = \"bootstrap\"` for every model."
          ),
          "i" = paste0(
            "Percentile CIs are quantiles of the bootstrap ",
            "replicates; they reuse the same resamples as the ",
            "bootstrap SEs (no second resampling pass)."
          ),
          "i" = paste0(
            "Set `vcov = \"bootstrap\"` (tune with `boot_n`), ",
            "or drop `ci_method = \"boot_percentile\"`."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
    if (!identical(standardized, "none")) {
      spicy_abort(
        c(
          paste0(
            "`ci_method = \"boot_percentile\"` is not available ",
            "with `standardized`."
          ),
          "i" = paste0(
            "Percentile CIs are quantiles of the raw-",
            "coefficient replicates; standardized betas would ",
            "need their own resampling scheme."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
  }

  # `df`: its form, then what each model and `ci_method` allow
  # (R/regression_df.R). After the `ci_method` checks, whose refusals
  # come first.
  validate_df_arg(df, models, vcov, cluster, ci_method, fallback, panel_req)

  # `standardized = "pseudo"` (Menard 2011 fully-standardized) is glm
  # only -- it derives SD(Y*) from the link-scale latent variance,
  # which is undefined for lm.
  if (identical(standardized, "pseudo")) {
    any_lm_only <- any(vapply(
      models,
      function(f) {
        inherits(f, "lm") && !inherits(f, c("glm", "mblogit"))
      },
      logical(1)
    ))
    if (any_lm_only) {
      spicy_abort(
        c(
          paste0(
            "`standardized = \"pseudo\"` (Menard 2011 fully-",
            "standardized) is defined for `glm` only."
          ),
          "i" = paste0(
            "Use `standardized = \"refit\"` for `lm` (refit on ",
            "z-scored data, Cohen et al. 2003) or one of `\"posthoc\"` / ",
            "`\"basic\"` / `\"smart\"` (algebraic scaling on the ",
            "fitted model)."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
  }

  # exponentiate: the "no effect" warning is emitted AFTER frame extraction
  # (see below, just after the frames loop), keyed on each frame's own
  # info$extras$exp_applied. Doing it post-extraction lets one check cover
  # every model class -- including polr / clm / multinom / fixest / betareg,
  # which have no stats::family() method -- instead of guessing the link of
  # each raw fit up front.

  # gaussian-glm caveat: the user fitted glm() with the default
  # (gaussian / identity) family, which is mathematically equivalent
  # to lm() but loses access to the variance-explained effect sizes
  # (partial_f2 / \u03B7\u00B2 / \u03C9\u00B2).
  # Following the "transparency over rejection" rule, we accept the
  # fit and surface the suggestion via spicy_caveat.
  for (i in seq_along(models)) {
    f <- models[[i]]
    # Only a PLAIN glm() earns the "use lm() instead" caveat. svyglm, gam/bam,
    # and other glm subclasses inherit "glm" but the refit-with-lm() suggestion
    # is wrong for them (it would drop the survey design / the smooth terms), so
    # gate on the leading class being exactly "glm".
    if (identical(class(f)[1L], "glm")) {
      fam <- stats::family(f)
      if (
        identical(fam$family, "gaussian") &&
          identical(fam$link, "identity")
      ) {
        spicy_warn(
          c(
            sprintf(
              "Model %d is a gaussian / identity glm.",
              .reg_model_index(i, panel_req)
            ),
            "i" = paste0(
              "This is mathematically equivalent to `lm()`. Refitting ",
              "with `lm()` gives access to the variance-explained ",
              "partial effect sizes (partial_f2 / \u03B7\u00B2 / \u03C9\u00B2), ",
              "which are not defined for the glm route."
            )
          ),
          class = "spicy_caveat"
        )
      }
    }
  }

  # Phase D -- argument values (steps 13-24)
  validate_ci_level(ci_level)
  validate_boot_n(boot_n)
  validate_logical_scalar(show_intercept, "show_intercept")
  validate_logical_scalar(nested, "nested")
  validate_caption_arg(title, "title")
  .check_note_args(note, note_add, note_source)
  note <- .note_raw_arg(note)
  note_add <- .note_raw_arg(note_add)
  note_source <- .note_raw_arg(note_source)
  validate_digit_arg(digits, "digits")
  # At least one decimal, as in the descriptive tables: a p-value with
  # none printed ".015" in the table and "<1" in `inline()`.
  validate_digit_arg(p_digits, "p_digits", min = 1L)
  validate_digit_arg(effect_size_digits, "effect_size_digits")
  validate_digit_arg(fit_digits, "fit_digits")
  validate_digit_arg(ic_digits, "ic_digits")
  validate_digit_arg(padding, "padding")
  validate_decimal_mark(decimal_mark)
  validate_reference_label(reference_label)
  reference_label <- reference_label %||% spicy_str("label_ref")
  validate_stars(stars)
  validate_p_adjust(p_adjust)
  # Finding (a) of the Bayesian recon: a posterior has no p-values, so a
  # p_adjust request was a silent no-op. Refuse it when every model is
  # Bayesian (mixed-class tables keep it: the frequentist columns adjust).
  if (
    !identical(p_adjust, "none") &&
      length(models) > 0L &&
      all(vapply(models, inherits, logical(1), c("stanreg", "brmsfit")))
  ) {
    spicy_abort(
      c(
        "`p_adjust` is not available for Bayesian fits: there are no p-values to adjust.",
        "i" = paste0(
          "Bayesian tables report posterior medians and ",
          "credible intervals; the probability-of-direction ",
          "column (`show_columns = \"pd\"`) is the closest ",
          "posterior summary."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  # The adjusted p-value column needs an adjustment to show.
  if ("p_adj" %in% show_columns && identical(p_adjust, "none")) {
    spicy_abort(
      c(
        "`show_columns = \"p_adj\"` needs a `p_adjust` method.",
        "i" = paste0(
          "E.g. `p_adjust = \"holm\"`: `p_adj` then shows the adjusted ",
          "p-values and `p` the unadjusted ones."
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  validate_keep_drop(keep, drop)
  validate_order_arg(order)
  # The value of `exponentiate` for each model.
  exp_by_model <- rep_len(exponentiate, n_models)
  validate_model_labels(model_labels, models)
  # Step 22b: the labels the columns will actually carry, resolved and
  # checked here so a collision fails before the extraction loop rather
  # than surfacing as two indistinguishable column groups. The
  # multinomial columns layout cannot reach it (single model, so the
  # resolved vector has one element).
  validate_resolved_model_labels(
    .resolve_model_labels(models, model_labels),
    models
  )
  # The column names carry the English default of an unnamed slot in
  # every language, so a slot named "Model 2" collides with it there too.
  validate_resolved_model_labels(
    .resolve_model_labels(models, model_labels, .spicy_fmt_en),
    models
  )
  if (!mn_columns_active) {
    # Multinomial columns layout: `outcome_labels` relabels the
    # category spanners instead of the per-model Outcome row; its
    # length (= number of non-reference categories) is validated in
    # .multinom_columns_spanners() at the explode.
    validate_outcome_labels(outcome_labels, models)
  }
  outcome_row_off <- isFALSE(outcome_labels)
  validate_predictor_labels(labels)
  # Random-effects display args: validate fail-fast (before the extraction
  # loop), so a bad value errors immediately instead of after the expensive
  # per-model extraction, and with a spicy_invalid_input class (finding m3).
  # Reused both to materialize the RE rows (in the loop) and by the footer.
  validate_logical_scalar(show_re, "show_re")
  validate_logical_scalar(show_components, "show_components")
  re_scale_val <- .validate_re_scale(re_scale)
  re_columns_val <- .validate_re_columns(re_columns)
  re_test_val <- .validate_re_test(re_test)
  if (!identical(re_test_val, "none")) {
    if (!isTRUE(show_re)) {
      spicy_abort(
        c(
          "`re_test` requires the random-effects rows (`show_re = TRUE`).",
          "i" = "The per-term test fills the p column of those rows."
        ),
        class = "spicy_invalid_input"
      )
    }
  }
  re_ci_val <- .validate_re_ci(re_ci, models)
  .plm_refuse_re_args(models, re_test_val, re_ci_val)
  if (identical(re_ci_val, "profile") && !isTRUE(show_re)) {
    spicy_abort(
      c(
        "`re_ci` requires the random-effects rows (`show_re = TRUE`).",
        "i" = "The profile CIs fill the CI cells of those rows."
      ),
      class = "spicy_invalid_input"
    )
  }

  # Phase E -- cross-arg semantic warnings (no errors). The
  # standardized x non-additive caveat is emitted later (after
  # extracts) since it inspects each fit. Q1 / Q2 conflict warnings
  # are runtime / orchestrator-only and emitted here. A warning about the
  # arguments alone, which every panel of a stacked table would repeat,
  # is gathered by its driver and shown once (`.reg_gather()`).
  .reg_warn_both_labels(model_labels, models)
  if (isFALSE(show_intercept) && !identical(intercept_position, "first")) {
    spicy_warn(
      c(
        paste0(
          "`intercept_position = \"",
          intercept_position,
          "\"` is ignored when `show_intercept = FALSE`."
        ),
        "i" = "Drop `intercept_position` or set `show_intercept = TRUE`."
      ),
      class = "spicy_ignored_arg",
      spicy_gather = .reg_gather(panel_req, "intercept_position")
    )
  }
  # AME visibility caveat: when `ame` and `p` are both shown but
  # `ame_p` is not, the rendered `p` column is the B (or beta) p-
  # value, not the AME p-value. The two are **mathematically
  # identical** for `lm` with main effects only (no interactions,
  # no nonlinear transforms), so emitting the caveat in that case
  # is a false alarm. Fire only when divergence is plausible:
  # any glm in the set, or any model with a non-additive term
  # (interaction / transform) detected by detect_non_additive_terms().
  if (
    all(c("ame", "p") %in% show_columns) &&
      !("ame_p" %in% show_columns)
  ) {
    any_glm <- any(vapply(models, inherits, logical(1), "glm"))
    any_non_additive <- any(vapply(
      models,
      function(f) {
        detect_non_additive_terms(f)$has_problem
      },
      logical(1)
    ))
    if (any_glm || any_non_additive) {
      spicy_warn(
        c(
          paste0(
            "`\"ame\"` and `\"p\"` shown without `\"ame_p\"`: the ",
            "`p` column is for B (or beta), not the AME. They can ",
            "differ under nonlinear links or interactions."
          ),
          "i" = "Add `\"ame_p\"` to display the AME-specific p-value."
        ),
        class = "spicy_caveat",
        spicy_gather = .reg_gather(panel_req, "ame_p")
      )
    }
  }
  # `boot_n` reaches the bootstrap variance and the survival estimands
  # (g-computation, bootstrapped whatever `vcov`); typed in a call that
  # runs neither, it reaches nothing. A fit-only table without `nested`
  # has said so already, with the other arguments it ignores.
  if (!missing(boot_n) && !(fit_only && !isTRUE(nested))) {
    vcov_all <- if (is.list(vcov)) vcov else list(vcov)
    runs_boot <- any(vapply(vcov_all, identical, logical(1), "bootstrap")) ||
      any(
        c(
          "rmst",
          "rmst_se",
          "rmst_ci",
          "rmst_p",
          "risk_diff",
          "risk_diff_se",
          "risk_diff_ci",
          "risk_diff_p"
        ) %in%
          show_columns
      )
    # A panel of a stacked table sees its own `vcov`: the side-by-side
    # table warns only when no model runs the bootstrap, so the driver
    # shows this warning only when every panel raised it.
    if (!runs_boot) {
      .warn_boot_n_ignored(
        "`vcov = \"bootstrap\"` and to the RMST and risk-difference columns",
        spicy_gather = .reg_gather(panel_req, "boot_n", every = TRUE)
      )
    }
  }
  # An argument of one route only (`word_path` for `output = "word"`,
  # ...) typed with another `output` reaches nothing.
  .warn_ignored_output_args(output, names(match.call()))

  # Phase F -- output-dependent resource validation (file paths,
  # optional packages). Fires only for the selected output.
  validate_output_resources(
    output,
    excel_path,
    word_path,
    word_append,
    excel_sheet = excel_sheet,
    excel_append = excel_append
  )

  # ====================================================================
  # End of validation cascade. Recycle vcov / cluster across models.
  # ====================================================================

  vcov_list <- if (is.list(vcov)) vcov else rep(list(vcov), n_models)
  df_list <- if (is.list(df)) df else rep(list(df), n_models)
  cluster_list <- if (is.list(cluster) && !is.atomic(cluster)) {
    cluster
  } else {
    rep(list(cluster), n_models)
  }

  # Detect AME-Satterthwaite path activation (Q14b)
  any_cr <- any(vapply(
    vcov_list,
    function(v) is.character(v) && startsWith(v, "CR"),
    logical(1)
  ))
  use_ame_satt <- any_cr && any(.AME_COLUMN_TOKENS %in% show_columns)

  # ---- Per-model extraction (Layer 1) ------------------------------------
  default_id <- function(i) paste0("M", i)
  model_ids <- if (!is.null(names(models)) && all(nzchar(names(models)))) {
    names(models)
  } else {
    vapply(seq_len(n_models), default_id, character(1))
  }

  # The estimand refusals and the warnings of the term-level tests raised
  # while the frames are built name the model only in a table of several
  # (.estimand_model_suffix(), .partial_model()).
  names_before <- .estimand_state$names
  .estimand_state$names <- if (.reg_model_count(n_models, panel_req) > 1L) {
    stats::setNames(
      .model_display_names(models, panel_req),
      panel_req$id %||% model_ids
    )
  }
  on.exit(.estimand_state$names <- names_before, add = TRUE)

  # A fixest model with fixed effects only has no row to show: refused
  # before the frames, where the messages know the names of the models.
  .with_public_call(.refuse_fixest_fe_only(models, panel_req), public_call)

  # Phase 0c sub-step C5: orchestrator now builds ONLY the frames list.
  # The legacy `extracts` list, the `.frame_to_legacy_extract()` adapter,
  # the legacy `apply_p_adjust()` -- all gone. Every downstream renderer
  # (title, footer, alignment, nested LRT) consumes frames directly.
  frames <- vector("list", n_models)
  # The quantity of the AME rows, read by every class that computes them
  # (`.ame_type_in_force()`, R/regression_ame.R), for the frames of this
  # call only.
  ame_type_before <- .ame_state$type
  .ame_state$type <- ame_type
  on.exit(.ame_state$type <- ame_type_before, add = TRUE)
  ame_re_before <- .ame_state$re
  .ame_state$re <- ame_re
  on.exit(.ame_state$re <- ame_re_before, add = TRUE)
  # The predictors whose AME is left empty for a jump of the prediction
  # (.ame_step_check()), gathered frame by frame for the note.
  ame_step_before <- .ame_state$step
  on.exit(.ame_state$step <- ame_step_before, add = TRUE)
  # The reasons the AME of others is left empty (.ame_step_for()), likewise.
  ame_undefined_before <- .ame_state$undefined
  on.exit(.ame_state$undefined <- ame_undefined_before, add = TRUE)
  # The model of the frame, which the AME warnings name (.ame_where()).
  ame_model_before <- .ame_state$model
  on.exit(.ame_state$model <- ame_model_before, add = TRUE)
  # The hypothesis of the term-level tests (`.partial_type_in_force()`,
  # R/regression_partial.R), likewise.
  partial_type_before <- .partial_state$type
  .partial_state$type <- partial_type
  on.exit(.partial_state$type <- partial_type_before, add = TRUE)
  # A warning of a frame that carries `spicy_once` is held and given once
  # per table, after the frames, naming its models when the table has
  # several (and once per stacked table, gathered). R's warning on the
  # dispersion of a glm with rows of zero weight, which every summary()
  # of the fit repeats, is held the same way (.is_zero_weight_dispersion()).
  once <- list()
  hold_once <- function(w) {
    key <- w$spicy_once
    if (is.null(key) && .is_zero_weight_dispersion(w)) {
      key <- "glm_zero_weight_dispersion"
    }
    if (!is.null(key)) {
      rec <- once[[key]] %||% list(cnd = w, idx = integer(), details = NULL)
      rec$idx <- c(rec$idx, i)
      rec$details <- c(rec$details, w$spicy_detail %||% NA_character_)
      once[[key]] <<- rec
      invokeRestart("muffleWarning")
    }
  }
  for (i in seq_len(n_models)) {
    .ame_state$step <- character()
    .ame_state$undefined <- character()
    .ame_state$model <- panel_req$id %||% model_ids[i]
    # The frame computes the variances (`R/vcov.R`): an estimator that
    # fails there is refused in the name of this function. The warnings
    # `hold_once` counts by model reach it first.
    frames[[i]] <- .engine_warnings_once(withCallingHandlers(
      warning = hold_once,
      .with_public_call(
        .reg_model_frame(
          models[[i]],
          mi$fits[[i]],
          fallback = fallback,
          # A panel of a stacked table names its model in the messages of
          # the frame as the side-by-side table would; its display keeps
          # `model_ids`, those of the model alone.
          model_id = panel_req$id %||% model_ids[i],
          vcov = vcov_list[[i]],
          cluster = cluster_list[[i]],
          mi_cluster = cluster_given[[i]],
          boot_n = boot_n,
          ci_level = ci_level,
          ci_method = ci_method,
          standardized = standardized,
          exponentiate = exp_by_model[[i]],
          show_columns = show_columns,
          show_fit_stats = show_fit_stats,
          use_ame_satterthwaite = use_ame_satt,
          cluster_name = cluster_names[i],
          re_ci = re_ci_val,
          show_re = isTRUE(show_re),
          tau = tau,
          at_time = at_time,
          df = df_list[[i]]
        ),
        public_call
      )
    ))
    # What the note names the AME of a continuous predictor by.
    frames[[i]]$info$extras$ame_type <- ame_type
    frames[[i]]$info$extras$ame_step <- unique(.ame_state$step)
    frames[[i]]$info$extras$ame_undefined <- .ame_state$undefined
    # The AME of a mixed model the note names (`ame_re`, resolved). A
    # table without an AME column names none: whether the fit has random
    # effects is not asked, and insight is not read.
    if (any(.AME_COLUMN_TOKENS %in% show_columns)) {
      frames[[i]]$info$extras$ame_re <- .ame_re_effective(
        models[[i]],
        .ame_re_resolve(models[[i]], ame_re)
      )
    }
    # What the note names the hypothesis of the partial statistics by.
    frames[[i]]$info$extras$partial_type <- partial_type
    # Truthfulness gate: `standardized` requires a class with a real
    # standardized-coefficients path (the beta attach). Classes without
    # one used to accept the argument and render the auto-injected beta
    # column entirely EMPTY -- silent wrong output under a requested
    # label. supports$standardise_refit is declared TRUE only where the
    # attach exists: lm / glm (incl. glm.nb) and the mixed engines
    # (lmer / glmer / glmmTMB / lme). Bayesian frames instead declare
    # standardise_algebraic (posthoc / basic / smart, exact affine
    # rescales of the draws); their refit / pseudo refusals fire
    # earlier, inside the frame method, with the Bayesian rationale.
    std_ok <- isTRUE(frames[[i]]$info$supports$standardise_refit) ||
      (isTRUE(frames[[i]]$info$supports$standardise_algebraic) &&
        standardized %in% c("posthoc", "basic", "smart"))
    if (!identical(standardized, "none") && !std_ok) {
      model_tag <- .reg_model_tag(models, i, panel_req)
      spicy_abort(
        c(
          sprintf(
            "`standardized = \"%s\"` is not supported for %s.",
            standardized,
            model_tag
          ),
          "i" = paste0(
            "Standardized coefficients are available for ",
            "`lm`, `glm` (incl. `MASS::glm.nb`), mixed ",
            "models (`lmer` / `glmer` / `glmmTMB` / ",
            "`nlme::lme`), and fixed-effects `stan_glm`",
            "-style and standard-formula `brm()` fits ",
            "(\"posthoc\" / \"basic\" / \"smart\")."
          ),
          # A remedy the class would refuse is not offered.
          "i" = if (isTRUE(frames[[i]]$info$supports$ame)) {
            paste0(
              "To compare predictor effects, use average marginal ",
              "effects: `show_columns = c(\"b\", \"ame\")`."
            )
          }
        ),
        class = "spicy_unsupported_standardized"
      )
    }
    # Truthfulness gate: RMST / risk-difference columns exist only for
    # coxph fits (the g-computation engine); any other class would
    # render the requested columns empty.
    wants_estimand <- any(
      c(
        "rmst",
        "rmst_se",
        "rmst_ci",
        "rmst_p",
        "risk_diff",
        "risk_diff_se",
        "risk_diff_ci",
        "risk_diff_p"
      ) %in%
        show_columns
    )
    if (
      wants_estimand &&
        !any(
          frames[[i]]$coefs$estimate_type %in%
            c("rmst", "risk_diff")
        ) &&
        # A supported class whose predictors were ALL transformed-only
        # produced zero rows legitimately (marker in extras + caveat
        # warning); only a class with no estimand machinery aborts.
        is.null(frames[[i]]$info$extras$survival_estimands)
    ) {
      .reg_abort_estimand_class(models, i, panel_req)
    }
    # Truthfulness gate: `show_columns = "n_events"` requires per-row
    # outcome event counts, which only binomial fits with an ungrouped
    # binary response provide (.attach_event_counts). A frame without
    # them would render a requested column entirely empty -- error
    # instead, naming the model.
    if ("n_events" %in% show_columns && is.null(frames[[i]]$coefs$events)) {
      model_tag <- .reg_model_tag(models, i, panel_req)
      spicy_abort(
        c(
          sprintf(
            "`show_columns = \"n_events\"` is not available for %s.",
            model_tag
          ),
          "i" = paste0(
            "Outcome event counts need a binary (binomial ",
            "family) outcome with an ungrouped 0/1, logical, ",
            "or two-level factor response -- or a coxph or ",
            "svycoxph fit on right-censored single-record data."
          ),
          "i" = paste0(
            "The model-total event count is also available ",
            "as a fit statistic for survival models: ",
            "`show_fit_stats = c(\"nobs\", \"n_events\")`."
          )
        ),
        class = "spicy_invalid_input"
      )
    }
    # Exponentiate centrally so EVERY model class honors `exponentiate = TRUE`
    # (OR / IRR / HR / RR / MR / TR), driven by each frame's own info$family /
    # info$supports rather than a per-class `family()` lookup. Classes that
    # exponentiate internally (lm/glm legacy, mixed, survival) set
    # info$extras$exp_applied = TRUE, so .apply_exp_to_frame() no-ops for them;
    # polr / clm / multinom / mlogit / betareg / fixest / pscl / rms / mgcv /
    # svyglm / stan -- which never applied exp -- are handled here.
    exp_out <- .apply_exp_to_frame(
      frames[[i]]$coefs,
      frames[[i]]$info,
      exp_by_model[[i]]
    )
    frames[[i]]$coefs <- exp_out$coefs
    frames[[i]]$info <- exp_out$info
    # The rows the exponentiation reached, for tidy() and the long output:
    # the B and beta rows of an exponentiated frame, here, before the rows
    # bound in below (cut-points, components, random effects), which carry
    # their own flag or none. A frame that knows its rows better (a table
    # of outcomes, whose blocks have their own scale) sets it itself.
    # The betas of a Bayesian model stay on the scale of the link.
    if (is.null(frames[[i]]$coefs$exponentiated)) {
      kept <- frames[[i]]$info$class %in%
        c("stanreg", "brmsfit") &
        frames[[i]]$coefs$estimate_type %in% "beta"
      frames[[i]]$coefs$exponentiated <- .reg_rows_exponentiated(
        frames[[i]]$coefs,
        isTRUE(frames[[i]]$info$extras$exp_applied) & !kept
      )
    }

    # The VIF of each term, after the exponentiation, which never touches
    # it. A pooled model has none (.check_vif_token()).
    if (!mi$pooled[[i]]) {
      frames[[i]] <- .attach_vif_to_frame(
        frames[[i]],
        models[[i]],
        show_columns,
        who = if (.reg_model_count(n_models, panel_req) > 1L) {
          .model_display_names(models, panel_req)[i]
        }
      )
    }

    # Attach precomputed non-additivity metadata so the standardized
    # caveat footer (build_standardized_caveat_footer_block_from_frames())
    # can decide without reaching back to the live fit.
    frames[[i]]$info$extras$non_additive <-
      detect_non_additive_terms(models[[i]])

    # Component blocks (zero-inflation / zero hurdle / dispersion) as labeled
    # subordinate rows blocks. Materialized AFTER the central exponentiate --
    # each block applies its OWN link-gated exp (logit -> OR; probit /
    # count-type / dispersion stay on the link scale) -- and BEFORE p_adjust:
    # component coefficients are substantive hypotheses and join the p-adjust
    # family (unlike ordinal thresholds).
    cb_i <- frames[[i]]$info$extras$component_blocks
    if (
      isTRUE(show_components) &&
        "b" %in% show_columns &&
        !is.null(cb_i) &&
        length(cb_i) > 0L
    ) {
      frames[[i]]$coefs <- .append_component_rows(
        frames[[i]]$coefs,
        cb_i,
        exp_by_model[[i]]
      )
      # Record whether each block's exp actually applied (footer gloss).
      frames[[i]]$info$extras$component_blocks <- lapply(cb_i, function(b) {
        b$exp_applied <- isTRUE(exp_by_model[[i]]) && isTRUE(b$exp_ok)
        b
      })
    }

    # The smooth terms of a GAM as a "Smooth terms" block (edf rows), after
    # the exponentiate, which never touches them, and before p_adjust,
    # whose family their tests join. Gated on the B column, which carries
    # the edf.
    st_i <- frames[[i]]$info$extras$smooth_terms
    if ("b" %in% show_columns && is.data.frame(st_i) && nrow(st_i) > 0L) {
      frames[[i]]$coefs <- .append_smooth_term_rows(
        frames[[i]]$coefs,
        st_i,
        robust = !.is_model_vcov(frames[[i]]$info$vcov_kind %||% "model")
      )
    }

    # p_adjust runs per model BEFORE alignment / keep-drop filtering
    # so the family is the model's full coefficient set (intercept
    # and reference rows excluded), not just the displayed subset.
    if (!identical(p_adjust, "none")) {
      frames[[i]]$coefs <- apply_p_adjust_to_frame_coefs(
        frames[[i]]$coefs,
        p_adjust,
        families = .reg_p_families_shown(
          show_columns,
          !is.null(resolve_stars_thresholds(stars))
        ),
        lead = .reg_p_lead(
          show_columns,
          !is.null(resolve_stars_thresholds(stars))
        )
      )
    }

    # Ordinal thresholds as a subordinate "Thresholds" block of rows
    # (show_thresholds = TRUE, the default). The (k - 1) cut-points stashed in
    # info$extras$thresholds become coefs rows HERE -- after exp + p_adjust, so
    # neither touches them: cut-points are never exponentiated, and they are not
    # part of the p-adjust family. Gated on a coefficient column being shown
    # (else the rows would render empty); when thresholds are not promoted to
    # rows they fall back to the compact footer line (titlefooter layer).
    thr_i <- frames[[i]]$info$extras$thresholds
    if (
      isTRUE(show_thresholds) &&
        any(c("b", "beta") %in% show_columns) &&
        !is.null(thr_i) &&
        is.data.frame(thr_i) &&
        nrow(thr_i) > 0L
    ) {
      frames[[i]]$coefs <- .append_threshold_rows(
        frames[[i]]$coefs,
        thr_i,
        ci_level,
        levels = frames[[i]]$info$extras$response_levels
      )
    }

    # Scale (dispersion) coefficients of a `scale = ~` clm: their own
    # "Scale effects" block, materialized here -- after exp + p_adjust, like
    # the thresholds -- because they act on log(sigma) of the latent variable
    # (exp(zeta) is a ratio of latent SDs, never an odds ratio). Gated on a
    # coefficient column being shown, else the rows would render empty.
    # Without the block the fit rendered as if its scale part did not exist.
    sc_i <- frames[[i]]$info$extras$scale_effects
    if (
      isTRUE(show_components) &&
        any(c("b", "beta") %in% show_columns) &&
        !is.null(sc_i) &&
        is.data.frame(sc_i) &&
        nrow(sc_i) > 0L
    ) {
      frames[[i]]$coefs <- .rbind_union(frames[[i]]$coefs, sc_i)
    }
    # The error terms of a selection model (sigma, rho, and the inverse
    # Mills ratio of a two-step fit), its "Error terms" block, materialized
    # at the same point and for the same reasons: they are no slope, so
    # they stay out of the exponentiation and of the p-adjust family. The
    # parameters of an mlogit fit that are no coefficient of a predictor
    # come the same way (.mlogit_aux_rows()).
    et_i <- frames[[i]]$info$extras$error_terms
    if (
      isTRUE(show_components) &&
        "b" %in% show_columns &&
        is.data.frame(et_i) &&
        nrow(et_i) > 0L
    ) {
      frames[[i]]$coefs <- .rbind_union(frames[[i]]$coefs, et_i)
    }

    # Random effects as a subordinate "Random effects" block of rows (show_re =
    # TRUE, the default). Materialized HERE -- after exp + p_adjust, so variance
    # components are never exponentiated or p-adjusted. Gated on a coefficient
    # column being shown (else the rows render empty). ICC / Groups (<factor>) / the
    # method tag and the chi-bar-squared LR test stay in the footer (they are
    # summaries, not estimated variance parameters).
    # Gated on the RAW coefficient column ("b"): a beta-only display has no
    # column a variance component can honestly fill (a vc is never
    # standardized), so the block is omitted rather than rendered empty.
    # The random effects of the zero-inflation and of the dispersion of a
    # glmmTMB fit are hidden with these parts.
    re_i <- frames[[i]]$info$random_effects
    if (!isTRUE(show_components) && !is.null(re_i)) {
      re_i <- .re_conditional(re_i)
      frames[[i]]$info$random_effects <- re_i
    }
    if (
      isTRUE(show_re) &&
        "b" %in% show_columns &&
        !is.null(re_i) &&
        is.data.frame(re_i$variance_components) &&
        nrow(re_i$variance_components) > 0L
    ) {
      # Opt-in per-term significance tests (LRT with the chi-bar-squared
      # boundary correction, or the exact RLRT): fill the otherwise-NA test
      # columns of the vc rows. Refits happen here, once per random term.
      term_tests <- if (!identical(re_test_val, "none")) {
        .compute_re_term_tests(
          models[[i]],
          re_test_val,
          components = isTRUE(show_components)
        )
      } else {
        NULL
      }
      frames[[i]]$coefs <- .append_random_effects_rows(
        frames[[i]]$coefs,
        re_i,
        re_scale = re_scale_val,
        term_tests = term_tests,
        re_test = re_test_val
      )
    }
  }
  for (key in names(once)) {
    held <- once[[key]]
    if (is.null(panel_req) && n_models == 1L) {
      if (length(unique(held$details)) > 1L) {
        # Two statistics of the model, in one warning.
        spicy_warn(
          .once_message(key, details = held$details),
          class = "spicy_fallback"
        )
      } else {
        warning(held$cnd)
      }
    } else {
      # The key is bound now: a stacked table builds the text later.
      once_build <- local({
        k <- key
        function(it) .once_message(k, it$names, it$details)
      })
      once_items <- list(
        names = .model_display_names(models, panel_req)[held$idx],
        details = held$details
      )
      spicy_warn(
        once_build(once_items),
        class = "spicy_fallback",
        spicy_gather = .reg_gather(panel_req, key, once_items, once_build)
      )
    }
  }

  # A model that reaches the renderer with no rows at all cannot produce
  # a table: build_regression_table() returns empty_render_table(), which
  # carries no fit statistics, no note and no structured view -- so the
  # caller gets a bare header, and as_structured() then refuses the
  # object for want of a view. Silence is the worst of the three possible
  # answers; say what emptied the table instead.
  #
  # Here, the route of a fit whose entire content is a block the caller
  # switched off. An intercept-only ordinal (`y ~ 1`) is that fit -- its
  # cut-points ARE the model, there is not one predictor coefficient
  # beside them -- and `show_thresholds = FALSE` removes them. Left alone
  # (the default), the same fit renders its Thresholds block and its fit
  # statistics normally. It is also the route of a fit in which spicy finds
  # no coefficient: its AME alone are no table of the "b" column either.
  # The other route, rows selected away by `keep`, `drop` or
  # `show_intercept`, is refused after the selection. A fit-only table
  # shows no row of coefficients and is not concerned.
  blocks_off <- lapply(
    frames,
    .reg_blocks_off,
    shown = c(
      show_thresholds = isTRUE(show_thresholds),
      show_re = isTRUE(show_re),
      show_components = isTRUE(show_components)
    ),
    b = "b" %in% show_columns
  )
  empty_frames <- !fit_only &
    vapply(
      seq_along(frames),
      function(i) {
        kinds <- unique(frames[[i]]$coefs$estimate_type)
        length(kinds) == 0L ||
          (identical(kinds, "ame") &&
            "b" %in% show_columns &&
            length(blocks_off[[i]]) == 0L)
      },
      logical(1)
    )
  # A model without a predictor (`y ~ 1`, a Cox model with strata() alone,
  # an estimatr fit that absorbs its fixed effects) has no coefficient to
  # show, and is the legitimate first model of a hierarchy: beside a model
  # with rows, its column carries the fit statistics alone. Its frame says
  # so in `extras$no_coefficients`.
  no_predictor <- vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$no_coefficients),
    logical(1)
  )
  if (!all(empty_frames)) {
    empty_frames <- empty_frames & !no_predictor
  } else if (all(no_predictor)) {
    spicy_abort(
      c(
        "A model without a predictor has no row to show on its own.",
        "i" = if (
          all(vapply(
            frames,
            function(fr) isTRUE(fr$info$supports$nested_lrt),
            logical(1)
          ))
        ) {
          paste0(
            "Give it as the first model of `nested = TRUE`, before a model ",
            "with predictors: its column then shows the fit statistics and ",
            "the next model its test against it."
          )
        }
      ),
      class = "spicy_invalid_input"
    )
  }
  if (any(empty_frames)) {
    mod_labels <- .model_display_names(models, panel_req)
    msg <- function(it) {
      hidden <- unique(it$off)
      off <- sprintf("`%s = FALSE`", setdiff(hidden, "show_columns"))
      c(
        sprintf(
          "%s %s no rows to show.",
          paste(it$names, collapse = ", "),
          if (length(it$names) > 1L) "have" else "has"
        ),
        if (identical(hidden, "show_thresholds")) {
          c(
            "i" = paste0(
              "This fit has no predictor coefficients -- its cut-points ",
              "are its whole content -- and `show_thresholds = FALSE` ",
              "hides them."
            ),
            "i" = "Drop `show_thresholds = FALSE` to see the cut-points."
          )
        } else if (length(off) > 0L) {
          c(
            "i" = "Every row the model could contribute has been switched off.",
            "i" = sprintf(
              "Drop %s to see them.",
              paste(off, collapse = " and ")
            )
          )
        } else if (length(hidden) > 0L) {
          c(
            "i" = "Its rows fill the `\"b\"` column, which the call leaves out.",
            "i" = "Add `\"b\"` to `show_columns` to see them."
          )
        } else {
          c(
            "i" = "No coefficient was found in the fit.",
            "i" = paste0(
              "If `coef()` returns some, please report this at ",
              "https://github.com/amaltawfik/spicy/issues."
            )
          )
        }
      )
    }
    items <- list(
      names = mod_labels[empty_frames],
      off = unlist(blocks_off[empty_frames])
    )
    spicy_abort(
      msg(items),
      class = "spicy_empty_table",
      spicy_gather = .reg_gather(panel_req, "empty_frames", items, msg)
    )
  }

  # Singular mixed fits: the table note states the FACT (boundary
  # estimate, SE/CI omitted); the actionable advice belongs here, to the
  # analyst, once per table -- not in a published table note.
  singular_mixed <- vapply(
    frames,
    function(fr) {
      isTRUE(fr$info$extras$has_singular) &&
        (fr$info$class %||% "") %in%
          c("lmerMod", "lmerModLmerTest", "glmerMod", "glmmTMB", "lme", "clmm")
    },
    logical(1)
  )
  if (any(singular_mixed)) {
    mod_labels <- .model_display_names(models, panel_req)
    # "exactly zero" would be false for three of the five classes: only
    # lme4 drives a collapsed component onto 0 itself. glmmTMB optimizes
    # the log-SD and nlme the log-Cholesky factor, where an exact 0 sits
    # at -Inf, so the estimate lands NEAR the boundary; and the
    # correlation regime (|r| = 1) has no zero variance at all.
    # `isSingular()` is lme4's, and lme4 is a Suggests: point there only
    # for the fits it can actually be run on, or the reader is sent to a
    # package they may not have, documenting a criterion that is not the
    # one applied to their model.
    advice_for <- function(classes) {
      out <- paste0(
        "Consider simplifying the random structure (drop the ",
        "offending term), or test whether it belongs with ",
        "`re_test = \"lrt\"`."
      )
      if (all(classes %in% c("lmerMod", "lmerModLmerTest", "glmerMod"))) {
        out <- paste0(out, " See `help(\"isSingular\", package = \"lme4\")`.")
      }
      out
    }
    singular_classes <- vapply(
      frames[singular_mixed],
      function(fr) fr$info$class %||% "",
      character(1)
    )
    msg <- function(it) {
      c(
        sprintf(
          paste0(
            "Singular fit (%s): the random-effect structure is estimated ",
            "at or near the boundary of the parameter space -- a variance ",
            "of 0, or a correlation at its limit."
          ),
          paste(it$names, collapse = ", ")
        ),
        "i" = advice_for(it$classes)
      )
    }
    items <- list(
      names = mod_labels[singular_mixed],
      classes = singular_classes
    )
    spicy_warn(
      msg(items),
      class = "spicy_caveat",
      spicy_gather = .reg_gather(panel_req, "singular_fit", items, msg)
    )
  }

  # An lme or gls whose data cannot be found (fitted without `data`, or
  # that object no longer exists where the model was fitted, or no longer
  # holds the rows of the fit, .nlme_get_data()): what is
  # computed from the data is left out, once per table. So is the reference
  # row of a factor for a fixest fit (.fixest_factors_unread()).
  no_data <- vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$data_not_found),
    logical(1)
  )
  if (any(no_data)) {
    mod_labels <- .model_display_names(models, panel_req)
    msg <- function(it) {
      c(
        sprintf(
          "The data of %s cannot be found: the call has no `data`, or that object has changed or no longer exists where the model was fitted.",
          paste(it$names, collapse = ", ")
        ),
        "i" = if (!all(it$fixest)) {
          paste0(
            "The table leaves out what is computed from the data: the ",
            "reference rows of the character variables, the conditional ",
            "R\u00B2, the test of the random effects, the partial tests and ",
            "the standardized coefficients."
          )
        },
        "i" = if (any(it$fixest)) {
          "The table has no reference row for the factors of a `fixest` fit, which does not keep their levels."
        },
        "i" = if (any(it$fixest)) {
          "The option `contrasts` may have changed instead: a `fixest` fit does not keep the one it was made under."
        },
        "i" = "Refit the model where its data exist."
      )
    }
    items <- list(
      names = mod_labels[no_data],
      fixest = vapply(
        frames[no_data],
        function(fr) identical(fr$info$class, "fixest"),
        logical(1)
      )
    )
    spicy_warn(
      msg(items),
      class = "spicy_fallback",
      spicy_gather = .reg_gather(panel_req, "data_not_found", items, msg)
    )
  }

  # An lme whose SE of the random effects are imprecise and could not be
  # computed again (.lme_exact_apvar()), once per table.
  imprecise <- vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$re_se_imprecise),
    logical(1)
  )
  if (any(imprecise)) {
    msg <- function(it) {
      c(
        sprintf(
          "The SE and CI of the random effects of %s may be wrong: the numerical derivatives behind them are imprecise.",
          paste(it$names, collapse = ", ")
        ),
        "i" = "The table fits the model again to compute them, and could not: its data are not found, or have changed.",
        "i" = "Refit the model where its data exist."
      )
    }
    items <- list(names = .model_display_names(models, panel_req)[imprecise])
    spicy_warn(
      msg(items),
      class = "spicy_caveat",
      spicy_gather = .reg_gather(panel_req, "re_se_imprecise", items, msg)
    )
  }

  # AME capability guard (finding M2): a class with no
  # average-marginal-effects backend (supports$ame = FALSE: coxph,
  # flexsurv) must REFUSE the request rather
  # than render an entirely empty column. In mixed tables where at least
  # one model can produce AME, the capable models populate their columns
  # and the incapable ones en-dash -- so only the all-incapable case
  # errors.
  if (any(.AME_COLUMN_TOKENS %in% show_columns)) {
    ame_ok <- vapply(
      frames,
      function(fr) {
        isTRUE(fr$info$supports$ame)
      },
      logical(1)
    )
    if (!any(ame_ok)) {
      classes <- unique(vapply(
        frames,
        function(fr) {
          fr$info$class %||% "?"
        },
        character(1)
      ))
      # Cox models have the ABSOLUTE estimand family instead: point
      # there rather than leaving the reader without a next step. (A
      # DESIGN-based Cox never reaches here: the all-Cox token gate in
      # validate_show_columns() refuses it first, with a hint of its own
      # that points at survey rather than at estimands it also refuses.)
      fixest_glm_hint <- paste0(
        "marginaleffects, which computes the AME, refuses a fixest GLM ",
        "with fixed effects (`feglm()`, `fepois()`, `femlm()`, ",
        "`fenegbin()`, whatever the family): it cannot take into account ",
        "the uncertainty of the fixed effects, which fixest does not ",
        "estimate. The AME is available for `feols()` and for a GLM ",
        "without fixed effects."
      )
      lean_fe <- vapply(frames, .fixest_lean_fe, logical(1))
      is_fixest <- vapply(
        frames,
        function(fr) inherits(attr(fr, "fit"), "fixest"),
        logical(1)
      )
      # Each refused fixest fit is named with its own reason. The ones
      # that are neither IV fits without exogenous regressor nor lean
      # feols fits with fixed effects are GLMs with fixed effects
      # (supports$ame of the fixest frame).
      fixest_names <- function(which) {
        paste(.model_display_names(models, panel_req)[which], collapse = ", ")
      }
      # A glmmTMB fit estimated by REML (supports$ame of its frame). Its
      # reason is named after the model when the table has several.
      reml <- vapply(
        frames,
        function(fr) is_reml_glmmTMB_fit(attr(fr, "fit")),
        logical(1)
      )
      named <- function(which, txt) {
        if (length(frames) > 1L) paste0(fixest_names(which), ": ", txt) else txt
      }
      # An IV fixest fit without exogenous regressor
      # (.fixest_iv_without_exogenous()).
      iv <- vapply(
        frames,
        function(fr) {
          f <- attr(fr, "fit")
          inherits(f, "fixest") && .fixest_iv_without_exogenous(f)
        },
        logical(1)
      )
      # The reason a vglm, an nls or an mlogit frame gives
      # (.vglm_ame_refused(), .nls_ame_refused(), .mlogit_ame_refused()).
      told <- lapply(frames, function(fr) fr$info$extras$ame_refused)
      has_told <- lengths(told) > 0L
      hint_told <- vapply(
        which(has_told),
        function(k) {
          named(seq_along(frames) == k, capitalize_first(told[[k]]))
        },
        character(1)
      )
      headline <- if (all(reml)) {
        "AME columns are not available for a `glmmTMB` fit estimated by REML."
      } else if (all(iv)) {
        paste0(
          "AME columns are not available for an instrumental-variables ",
          "`fixest` fit without an exogenous regressor."
        )
      } else {
        sprintf(
          "AME columns are not available for %s.",
          .fmt_and(paste0("`", classes, "`"))
        )
      }
      hint_reml <- if (any(reml)) {
        c(
          named(
            reml,
            paste0(
              "Under REML, glmmTMB integrates the fixed effects out with ",
              "the random effects, so the delta method of the AME cannot ",
              "perturb them and the standard error comes out near zero."
            )
          ),
          "Refit with `REML = FALSE` to report the AME."
        )
      }
      hint_main <- if (all(reml | has_told)) {
        NULL
      } else if (any(classes %in% c("coxph", "cph"))) {
        paste0(
          "For a Cox model, the absolute-effect columns are the RMST ",
          "and risk differences: `show_columns = c(\"b\", \"rmst\")` ",
          "with `tau = `, or `\"risk_diff\"` with `at_time = `."
        )
      } else if (any(classes == "flexsurvreg")) {
        c(
          paste0(
            "The mean survival time of a parametric model extrapolates ",
            "beyond the follow-up and can be infinite."
          ),
          paste0(
            "Use `\"rmst\"` with `tau = `, or `\"risk_diff\"` with ",
            "`at_time = `."
          )
        )
      } else if (any(is_fixest)) {
        c(
          if (any(iv)) {
            c(
              named(
                iv,
                paste0(
                  "fixest's `predict()` leaves the endogenous regressors ",
                  "out of a prediction on new data when the second stage ",
                  "has no exogenous regressor (`y ~ 1 | x ~ z`), so the ",
                  "AME of each would be 0."
                )
              ),
              paste0(
                "In a linear IV model the AME of a regressor that enters ",
                "linearly is its coefficient. `ivreg::ivreg()`, ",
                "`AER::ivreg()` and `estimatr::iv_robust()` fits have the ",
                "AME columns."
              )
            )
          },
          if (any(lean_fe & !iv)) {
            sprintf(
              paste0(
                "%s: a fixest fit with fixed effects and `lean = TRUE` ",
                "keeps too little for marginaleffects to predict from it. ",
                "Re-estimate it with `lean = FALSE`."
              ),
              fixest_names(lean_fe & !iv)
            )
          },
          if (any(is_fixest & !lean_fe & !iv)) {
            paste0(
              fixest_names(is_fixest & !lean_fe & !iv),
              ": ",
              fixest_glm_hint
            )
          }
        )
      } else if (all(classes == "plm")) {
        # Every plm frame refuses the AME for an instrumented fit alone
        # (supports$ame of R/regression_frame_plm.R).
        paste0(
          "The AME of a panel model with instruments is not computed: ",
          "marginaleffects, which computes it, fails on an instrumented ",
          "`plm` fit."
        )
      } else {
        paste0(
          "No average-marginal-effects backend exists for this class ",
          "(see ?table_regression_models, column AME)."
        )
      }
      hint_main <- c(hint_reml, hint_told, hint_main)
      spicy_abort(
        c(
          headline,
          stats::setNames(hint_main, rep("i", length(hint_main))),
          "i" = "Drop the AME token(s) from `show_columns`."
        ),
        class = "spicy_invalid_input"
      )
    }
    # Some models fill the AME columns and others cannot: the cells of the
    # latter stay empty, and the table says so once (2026-12-18). A frame
    # that declares no AME backend but carries AME rows (the pooled frame
    # of table_regression_uv(), whose rows come from its fits) is not one
    # of them.
    ame_empty <- !ame_ok &
      !vapply(
        frames,
        function(fr) any(fr$coefs$estimate_type == "ame"),
        logical(1)
      )
    if (any(ame_empty)) {
      .warn_ame_columns_empty(frames, models, panel_req, ame_empty)
    }
  }

  # Partial-effect-size capability guard (decision 41). Same shape as
  # the AME guard above, reading the same kind of declaration: a class
  # whose builder emits no term-level partial rows must REFUSE the
  # token rather than render an entirely empty column. The pre-frame
  # gate in validate_class_appropriate_tokens() only arbitrates WHICH
  # partial estimand a class may ask for (variance-explained on lm,
  # chi-square on glm and on the mixed families, F on a glm whose
  # dispersion is estimated); it says nothing about
  # the classes that have neither, and those used to reach the renderer
  # and print a column of dashes. `supports$partial_effect_size` is the
  # authority here, so a builder that mis-declares now visibly changes
  # what the table refuses.
  if (any(.PARTIAL_ES_TOKENS %in% show_columns)) {
    partial_ok <- vapply(
      frames,
      function(fr) {
        isTRUE(fr$info$supports$partial_effect_size)
      },
      logical(1)
    )
    if (!any(partial_ok)) {
      classes <- .frame_class_labels(frames)
      spicy_abort(
        c(
          sprintf(
            "Term-level columns (`partial_*`) are not available for %s.",
            .fmt_and(paste0("`", classes, "`"))
          ),
          "i" = paste0(
            "The partial effect sizes (`partial_f2`, `partial_eta2`, ",
            "`partial_omega2`) are defined here for the least-squares ",
            "families. The term-level tests are `partial_f` for `lm` and ",
            "for a `glm` whose dispersion is estimated, and `partial_chi2` ",
            "for `glm`, `logistf`, `coxph`, `survreg`, `polr` and the ",
            "mixed-effects families. This class has ",
            "neither (see ?table_regression_models)."
          ),
          # FLIC and FLAC correct the predictions of a Firth fit after the
          # fact; spicy computes no term-level test for them.
          "i" = if (any(classes %in% c("flic", "flac"))) {
            paste0(
              "A FLIC or FLAC fit corrects the predicted probabilities of a ",
              "Firth fit, and spicy computes no term-level test for it. The ",
              "slopes of a FLIC fit are those of its Firth fit: ",
              "`partial_chi2` of the `logistf()` fit tests them. For a FLAC ",
              "fit, `drop1()` of logistf tests each term on the augmented ",
              "data."
            )
          },
          "i" = "Drop the `partial_*` token(s) from `show_columns`.",
          "i" = if (any(classes %in% c("svyglm", "svyolr", "svycoxph"))) {
            "For a design-based fit, test a term with `survey::regTermTest(fit, ~term)`."
          }
        ),
        class = "spicy_invalid_input"
      )
    }
  }

  # Nested-comparison capability guard (decision 41). `nested = TRUE`
  # on a model that cannot be compared to its predecessor used to
  # render a block of en-dashed change rows -- an answer-shaped
  # absence. Refuse instead, reading `supports$nested_lrt`. The GEE
  # refusal in validate_nested_alignment() still fires first, before any
  # frame exists, and keeps its own QIC hint; this guard covers the
  # classes with no pre-frame gate of their own (design-based fits,
  # Bayesian fits, lm_robust, ivreg).
  #
  # ONE incapable model is enough to refuse, unlike the column guards
  # above. A column is independent per model -- a mixed lm + glm table
  # fills the capable side and en-dashes the other, which is the
  # intended reading. A hierarchy is a SEQUENCE: every change statistic
  # is a statement about an adjacent PAIR, so a fit that cannot enter a
  # comparison silently removes the comparison the table exists for.
  # There is no capable side to fall back on. A panel of a nested stack
  # answers for its own model.
  if ((isTRUE(nested) && length(frames) >= 2L) || !is.null(panel_req$nested)) {
    nested_ok <- vapply(
      frames,
      function(fr) {
        isTRUE(fr$info$supports$nested_lrt)
      },
      logical(1)
    )
    if (!all(nested_ok)) {
      classes <- .frame_class_labels(frames[!nested_ok])
      # A vglm fit is refused for its family, not for its class.
      no_ll <- unique(unlist(lapply(frames[!nested_ok], function(fr) {
        if (identical(fr$info$class, "vglm")) fr$info$family$family
      })))
      others <- setdiff(classes, if (length(no_ll)) "vglm")
      spicy_abort(
        c(
          sprintf(
            "`nested = TRUE` is not available for %s.",
            .fmt_and(c(
              sprintf("`%s`", others),
              sprintf("`vglm` fits of the `%s` family", no_ll)
            ))
          ),
          "x" = if (length(no_ll)) {
            "VGAM has no usable log-likelihood for this family."
          },
          "i" = paste0(
            "The change statistics compare each model with the one before ",
            "it",
            if (length(others)) {
              ", and this class has no test of two nested fits here"
            },
            ". One model that cannot be compared removes the comparison for the ",
            "whole table."
          ),
          "i" = "Render the models side by side with `nested = FALSE`.",
          # survey's own tests, where a design fit is the refused one:
          # anova() has methods for svyglm and svycoxph, not svyolr.
          "i" = if (any(classes %in% c("svyglm", "svyolr", "svycoxph"))) {
            paste0(
              "For a design-based fit, test a term with ",
              "`survey::regTermTest(fit, ~term)`. Two nested `svyglm()` or ",
              "`svycoxph()` fits are compared by `anova(fit0, fit)`."
            )
          }
        ),
        class = "spicy_invalid_input"
      )
    }
  }
  # Panel k of a nested stack asks it of the pair k - 1, k, once its own
  # class guard has passed (panel 1 has passed it for model 1).
  if (isTRUE(nested) && length(models) >= 2L && is.null(panel_req)) {
    check_nested_terms(models, call = rlang::current_env())
  } else if (!is.null(panel_req$nested$prev_fit)) {
    check_nested_terms(
      list(panel_req$nested$prev_fit, models[[1L]]),
      call = rlang::current_env(),
      first = panel_req$nested$k - 1L
    )
  }

  # `exponentiate = TRUE` and `re_*` no-op detection, once every frame is
  # built. The panel of a stack leaves it to the driver, which asks every
  # model.
  if (is.null(panel_req)) {
    .reg_warn_exponentiate_noop(
      frames,
      exponentiate,
      .model_display_names(models)
    )
    .reg_warn_re_args_noop(frames, re_scale, re_columns, re_test, re_ci)
  }
  # A default column that no row of any model fills (no p-value for an
  # arima read by broom, no SE or p for an rq under `vcov = "rank"`) is
  # left out. Asked for by `show_columns`, it stays with its dashes.
  if (default_columns) {
    cols <- c(se = "std_error", ci = "ci_lower", p = "p_value")
    none <- vapply(
      cols,
      function(cl) {
        all(is.na(unlist(lapply(frames, function(f) f$coefs[[cl]]))))
      },
      NA
    )
    show_columns <- setdiff(show_columns, names(cols)[none])
  }

  # Standardized-on-non-additive caveat (Q15, Phase E)
  emit_standardized_caveat_if_needed(
    models,
    standardized,
    panel = panel_req,
    methods = vapply(frames, .beta_method, character(1), standardized)
  )

  # Nested-comparison change stats (APA Table 7.15 in-table rows).
  # Augments each `frames[[i]]$info$fit_stats` list with `r2_change`,
  # `f_change`, `p_change`, etc. (NA for Model 1). MUST run BEFORE
  # align_frames() because align_frames() rbinds the per-model
  # fit_stats and the column schemas have to be uniform.
  # Phase 0c sub-step C3: attach to frames; the legacy path
  # (attach_nested_stats_to_extracts) is no longer called because
  # align_frames() reads from frames directly.
  # Under a non-classical vcov the change test of a pair is a Wald test
  # on the current model's matrix, shown in its own rows ("Wald
  # F-change", "Wald chi^2 (change)") next to the classical test rows.
  # The warning of a pair without a test waits for the check of the
  # requested rows, whose error gives the same reason.
  pair_warnings <- list()
  mi_pairs <- Map(
    function(f, cl) if (!is.null(f)) list(fits = f, cluster = cl),
    mi$fits,
    cluster_given
  )
  if (isTRUE(nested)) {
    frames <- withCallingHandlers(
      .engine_warnings_once(attach_nested_stats_to_frames(
        frames,
        models,
        vcov_list = vcov_list,
        cluster_list = cluster_list,
        mi = mi_pairs
      )),
      warning = function(w) {
        if (!is.null(w$spicy_pair)) {
          pair_warnings[[length(pair_warnings) + 1L]] <<- w
          invokeRestart("muffleWarning")
        }
      }
    )
    show_fit_stats <- insert_wald_change_tokens(show_fit_stats, frames)
  } else if (!is.null(panel_req$nested$prev_fit)) {
    # Panel k of a nested stack: model k against model k - 1.
    frames <- .engine_warnings_once(.reg_attach_panel_change(
      frames,
      models,
      vcov_list,
      cluster_list,
      panel_req$nested,
      mi_pairs
    ))
    show_fit_stats <- insert_wald_change_tokens(show_fit_stats, frames)
  }
  # A token the call names must give a row for some model, once the
  # frames carry every value, the change rows included. The panel of a
  # stack leaves it to the driver, which sees every panel's frames.
  if (is.null(panel_req)) {
    .reg_check_requested_rows(
      models,
      frames,
      requested_fit_stats,
      nested = isTRUE(nested) && length(models) >= 2L,
      pair_warnings = pair_warnings
    )
    .reg_check_df_column(models, frames, show_columns)
    .reg_check_n_column(frames, show_columns)
    lapply(pair_warnings, warning)
    .reg_warn_iv_no_likelihood(models, requested_fit_stats)
  }
  if (fit_only) {
    .reg_warn_ic_not_comparable(models, frames, show_fit_stats)
  }

  # ---- Variable labels (decision 54) -------------------------------------
  # One resolution of `labels` for the whole table: the display of each
  # frame's outcome, which the title and the outcome-headed column groups
  # read from `info$dv_display`, and the row lookup the renderer takes as
  # its `labels`. Before the explode, which copies each frame's info.
  # A name of `labels` or `note_labels` that is no outcome, term label or
  # coefficient name of the table warns, and is left out, as in the
  # descriptive tables (`.warn_unknown_label_names()`), once the rows are
  # aligned (below).
  var_labs <- .reg_variable_labels(
    labels,
    models,
    frames,
    grouped = identical(factor_layout, "grouped")
  )
  # A table of outcomes: the label of each block, and the outcomes the
  # note names its models by.
  ob_labs <- .reg_outcome_block_labels(frames, var_labs$terms)
  var_labs$terms <- ob_labs$terms
  frames <- ob_labs$frames
  for (i in seq_along(frames)) {
    frames[[i]]$info$dv_display <- var_labs$outcomes[[i]]
  }
  # The outcome as the title names it, `info$dv_note`: the label
  # `note_labels` gives it, else its display. The column groups the
  # outcomes head keep the display.
  dv_notes <- .reg_outcome_notes(frames, var_labs, models, note_labels)
  for (i in seq_along(frames)) {
    frames[[i]]$info$dv_note <- dv_notes[[i]]
  }
  # The driver of a stack titles and labels the panels from their frames.
  if (!is.null(panel_req)) {
    .reg_panel$frames <- c(.reg_panel$frames, frames)
  }

  # ---- Multinomial outcome-as-columns explode (display only) -------------
  # The publication layout for a single multinom model: one column
  # group per outcome category. The explode swaps in per-category
  # pseudo-model frames for ALIGN + RENDER (and the display-facing
  # footer themes); the title builder keeps reading the ORIGINAL
  # frames (one model), and so does the dispatch payload below --
  # tidy() and output = "long" keep the long frame with outcome_level
  # and prefixed terms. See R/regression_multinom_layout.R.
  frames_render <- frames
  model_ids_render <- model_ids
  mn_spanners <- NULL
  mn_exploded <- FALSE
  if (mn_columns_active) {
    ex <- .explode_multinom_frame(frames[[1L]])
    if (!is.null(ex)) {
      frames_render <- ex$frames
      model_ids_render <- ex$model_ids
      # `outcome_labels = FALSE` is documented as "suppress the
      # Outcome body row"; the columns layout has no such row, so
      # FALSE is a no-op here (not an override).
      if (isFALSE(outcome_labels)) {
        outcome_labels <- NULL
      }
      mn_spanners <- .multinom_columns_spanners(
        ex$spanners %||% ex$model_ids,
        frames[[1L]]$info$extras$reference_outcome %||% NA_character_,
        outcome_labels,
        selection = !is.null(ex$spanners)
      )
      # `outcome_labels` is consumed as the spanner override in this
      # layout: the renderer's per-model Outcome row must not also
      # fire on the pseudo-models.
      outcome_labels <- NULL
      mn_exploded <- TRUE
    }
  }
  # A selection model beside a model of another class: its two equations
  # as column groups, the other models unchanged; `sel_owner` maps each
  # group to its model.
  sel_mixed <- !fit_only &&
    is.null(panel_req) &&
    .selection_columns_mixed(models, nested)
  sel_owner <- seq_along(frames)
  if (sel_mixed) {
    ex <- .explode_selection_mixed(
      frames,
      model_ids,
      .resolve_model_labels(models, model_labels) %||%
        spicy_fmt("label_model_name", seq_len(n_models)),
      .resolve_model_labels(models, model_labels, .spicy_fmt_en) %||%
        .spicy_fmt_en("label_model_name", seq_len(n_models)),
      models
    )
    frames_render <- ex$frames
    model_ids_render <- ex$model_ids
    sel_owner <- ex$owner
    sel_labels <- ex$labels
    sel_keys <- ex$keys
    # The selection variable is named as any outcome of the table:
    # `labels`, else its `label` attribute on the attribute base.
    sel_dv <- which(duplicated(sel_owner))
    sel_disp <- .reg_variable_labels(
      labels,
      models[sel_owner[sel_dv]],
      frames_render[sel_dv]
    )$outcomes
    for (k in seq_along(sel_dv)) {
      frames_render[[sel_dv[[k]]]]$info$dv_display <- sel_disp[[k]]
    }
  }

  # ---- Multi-model alignment + wide pivot (Layer 2) ----------------------
  # align_frames() consumes the frames list directly and produces the
  # aligned long-format data structure consumed by the body builder.
  # The rows of an interaction with a factor are grouped under a header
  # here, for the display (`.reg_interaction_blocks()`).
  aligned <- align_frames(
    frames_render,
    model_ids = model_ids_render,
    show_intercept = show_intercept,
    intercept_position = intercept_position,
    reference_style = reference_style,
    interactions = TRUE,
    b_shown = any(c("b", "beta") %in% show_columns)
  )

  # `keep` / `drop` filter -- runs AFTER alignment (so canonical term
  # ordering is preserved for the surviving terms) and AFTER
  # p_adjust (so adjusted p-values reflect the model's full
  # coefficient family, not just the displayed subset). A panel of a
  # stacked table matches the patterns against its own model only: it
  # leaves the terms it saw to its driver, which warns once about a
  # pattern no model matches.
  filter_terms <- unique(
    .reg_filter_terms(aligned$coefs_aligned, aligned$coef_terms)
  )
  # The patterns of `order` are judged against the rows before `keep` and
  # `drop` filter them, by the driver of a stacked table against every
  # panel.
  order_seen <- .reg_order_seen(aligned)
  if (!is.null(panel_req)) {
    .reg_panel$terms <- c(.reg_panel$terms, list(filter_terms))
    .reg_panel$order_seen <- c(.reg_panel$order_seen, list(order_seen))
  } else {
    .reg_check_order_patterns(order, order_seen)
  }
  # The warning on a name of `labels` that names nothing lists the terms
  # the warning of `keep` lists, which the models name and the reader may
  # not know. The panel of a stack names one model only: its driver
  # checks the names against all.
  if (is.null(panel_req)) {
    # Beside another class, the selection variable is the outcome of a
    # group, which `labels` names.
    .reg_warn_label_names(
      models,
      if (sel_mixed) frames_render else frames,
      labels,
      note_labels,
      filter_terms,
      grouped = identical(factor_layout, "grouped")
    )
  }
  aligned <- apply_keep_drop_filter(
    aligned,
    keep = keep,
    drop = drop,
    warn = is.null(panel_req)
  )
  aligned <- apply_order(aligned, order)
  # The error terms each selection or mlogit model still shows, for the note
  # that defines them. A selection model alone shows them under its first
  # equation group.
  ca_err <- aligned$coefs_aligned$factor_term %in% .REG_BLOCKS_AUX
  for (i in seq_along(frames)) {
    if (is.data.frame(frames[[i]]$info$extras$error_terms)) {
      frames[[i]]$info$extras$error_terms_shown <- .reg_filter_terms(
        aligned$coefs_aligned
      )[
        ca_err &
          aligned$coefs_aligned$model_id %in%
            if (mn_exploded) {
              model_ids_render
            } else {
              model_ids_render[sel_owner == i]
            }
      ]
    }
  }
  # A table whose row selection (`keep`, `drop`, `show_intercept =
  # FALSE`) leaves no coefficient row of any model has nothing to show:
  # the renderer would return a bare header without fit statistics, note
  # or typed view. Several models where only some lose all their rows
  # still make a table, each keeping its fit statistics. A fit-only
  # table drops them all: its long output, `tidy()`, has no row, with
  # the columns of the others.
  if (fit_only) {
    aligned$coefs_aligned <- aligned$coefs_aligned[0L, , drop = FALSE]
  } else if (NROW(aligned$coefs_aligned) == 0L) {
    .reg_abort_no_rows(
      models,
      keep,
      drop,
      show_intercept,
      panel_req,
      hid_thresholds = !isTRUE(show_thresholds) &&
        any(vapply(
          frames,
          function(fr) {
            thr <- fr$info$extras$thresholds
            is.data.frame(thr) && nrow(thr) > 0L
          },
          logical(1)
        ))
    )
  }

  # Dispatch payload: under the columns layout, tidy() and
  # `output = "long"` must keep the original long frame (a
  # DISPLAY-only change), so the data-facing alignment is rebuilt
  # from the un-exploded frames. Row selection (keep / drop /
  # show_intercept) already ran on the DISPLAY alignment against
  # BARE terms; one namespace must govern both views, so each
  # prefixed row is mapped to its bare term and kept exactly when
  # that term survived. Re-running the user regexes against the
  # prefixed terms instead would silently select different rows
  # (`keep = "^age$"` matches "age" but not "Student: age"), and
  # align_frames()'s own intercept filter never matches
  # "Student: (Intercept)".
  aligned_data <- if (mn_exploded || sel_mixed) {
    ad <- align_frames(
      frames,
      model_ids = model_ids,
      show_intercept = show_intercept,
      intercept_position = intercept_position,
      reference_style = reference_style
    )
    ca <- ad$coefs_aligned
    lvl <- ca$outcome_level
    bare <- ifelse(
      !is.na(lvl) & startsWith(ca$term, paste0(lvl, ": ")),
      substring(ca$term, nchar(lvl) + 3L),
      ca$term
    )
    # Beside other models, only a selection model shows bare terms.
    exploded_ids <- model_ids[unique(sel_owner[duplicated(sel_owner)])]
    if (sel_mixed) {
      bare <- ifelse(ca$model_id %in% exploded_ids, bare, ca$term)
    }
    # A row the display keys as another model names it (a brms level) is
    # kept under its own name, and takes the place of that key.
    keys <- aligned$coef_terms
    seen <- unique(aligned$coefs_aligned$term)
    kept <- bare %in%
      c(seen, .reg_coef_terms(aligned$coefs_aligned, keys))
    keyed <- match(bare, keys$name)
    keyed[bare %in% seen] <- NA
    bare[!is.na(keyed)] <- keys$key[keyed[!is.na(keyed)]]
    ad$coefs_aligned <- ca[kept, , drop = FALSE]
    # The rows in the order the display took under `order`.
    if (!is.null(order)) {
      ad$coefs_aligned <- .reg_rows_in_term_order(
        ad$coefs_aligned,
        bare[kept],
        aligned$term_order
      )
    }
    ad
  } else {
    # A table of outcomes names each row by its model's coefficient, and
    # the rows of an interaction are plain rows again.
    .reg_interaction_unblock(.reg_dekey_aligned(aligned, frames))
  }

  # glance(): a table of outcomes gives the fit statistics of each of its
  # models, one row per outcome, where the table shows none.
  aligned_data$fit_stats_data <- .reg_block_fit_stats(frames, model_ids)

  # ---- Title + footer (Step 7) -------------------------------------------
  # `title` / `note` resolution: NULL -> auto, FALSE -> suppress,
  # character -> override. The auto-build is gated by `is.null(title)`
  # only; the footer side of the resolution lives below (`footer_main`
  # is always built so its diagnostic side-effects still fire, e.g. the
  # "none" + flat informational message tied to reference_style; the
  # override / suppression happens last). Whether the caller typed the
  # title is kept on the table: `table_stack()` labels a panel by its
  # title only then.
  title_typed <- is.character(title) && any(nzchar(title))
  title <- if (is.null(title)) {
    # The title was the first renderer to read frames directly; the
    # footer, body and alignment followed, and the legacy extract shape
    # is gone.
    build_regression_title_from_frames(
      frames,
      nested = nested,
      decimal_mark = decimal_mark
    )
  } else if (isFALSE(title)) {
    NULL
  } else {
    as.character(title)
  }
  # The footer dispatcher reads from frames directly, each builder
  # calling its _from_frames sibling. The legacy build_regression_footer()
  # it replaced no longer exists.
  # `re_scale_val` / `re_columns_val` were validated fail-fast up top (finding
  # m3) and reused to materialize the RE rows; thread them through the footer.

  # Phase 7c22 (item f): pass the surviving parent_vars (post keep /
  # drop filter) so the polynomial-trends footer note suppresses when
  # the ordered factor isn't actually displayed in the table.
  # `aligned$coefs_aligned` has `factor_term` (parent name for factor
  # rows, NA for non-factor rows) instead of the frame's `parent_var`
  # column. Coalesce to recover the parent-var view of the display.
  # A table of outcomes names the variables of its rows by their models'
  # terms, not by the outcome keys of its blocks.
  ca <- .reg_interaction_unblock(
    .reg_dekey_aligned(aligned, frames)
  )$coefs_aligned
  frames_render_note <- .reg_dekey_frames(frames_render)
  displayed_parent_vars <- unique(ifelse(
    is.na(ca$factor_term),
    ca$term,
    ca$factor_term
  ))

  # The same resolved vector step 22b guarded, so the FOOTER cites the
  # labels the column spanners display. The multinomial columns layout
  # is excluded: its "models" are outcome categories and its footer
  # never prints per-model lines. NULL means default labels;
  # .model_line() then prints "Model %d", byte-identical to the
  # historical footer.
  named_model_labels <- if (mn_exploded) {
    NULL
  } else {
    .resolve_model_labels(models, model_labels)
  }
  # The same labels for the column names: the English default where the
  # registry fills a slot ("Model 2: B" under every language).
  named_model_keys <- if (mn_exploded) {
    NULL
  } else {
    .resolve_model_labels(models, model_labels, .spicy_fmt_en)
  }

  # Footer: model-facing themes read `frames` (one entry per model);
  # the label-reading themes (reference categories, polynomial
  # trends) read the DISPLAY frames -- under the columns layout the
  # original prefixed labels would print pseudo-levels like
  # "sex = Student: Female" once per equation. The parts of the note are
  # kept on the table, for `table_stack()` to merge the notes of panels.
  footer_parts <- build_regression_footer_from_frames(
    frames,
    frames_display = frames_render_note,
    standardized = standardized,
    p_adjust = p_adjust,
    stars = stars,
    nested = nested,
    show_columns = show_columns,
    show_fit_stats = show_fit_stats,
    reference_style = reference_style,
    show_re = isTRUE(show_re),
    re_scale = re_scale_val,
    re_columns = re_columns_val,
    re_test = re_test_val,
    displayed_parent_vars = displayed_parent_vars,
    coded = .reg_coded_factors(.reg_dekey_aligned(aligned, frames)),
    decimal_mark = decimal_mark,
    model_labels = named_model_labels,
    note_add = note_add,
    note_source = note_source,
    parts = TRUE,
    show_intercept = show_intercept,
    # The label the intercept row shows, which the note names.
    intercept_label = resolve_label("(Intercept)", var_labs$terms),
    # The labels of the other rows, for the intercept of a component
    # block ("Zero-inflation::(Intercept)").
    term_labels = var_labs$terms,
    factor_layout = factor_layout,
    fit_only = fit_only,
    column_labels = column_labels,
    note_labels = note_labels
  )
  # The labels a sentence of the note may open with: the stack keeps their
  # case after the label of a panel (`.case_after_label()`).
  footer_parts$heads <- unique(c(
    .note_label_heads(frames),
    named_model_labels,
    names(models),
    unlist(column_labels, use.names = FALSE),
    unlist(var_labs$terms, use.names = FALSE)
  ))
  # The headers the user typed open a sentence even before a space.
  footer_parts$headers <- unique(unlist(column_labels, use.names = FALSE))
  # `fit_stats_layout = "note"`: the fit statistics leave the body for the
  # head of the paragraph of the sample.
  if (identical(fit_stats_layout, "note")) {
    footer_parts$missing <- c(
      .reg_fit_stats_note(
        aligned,
        show_fit_stats,
        model_ids = model_ids_render,
        # The name the model's columns carry when the call names it (the
        # "Multivariable" model of a univariable screen), else the note's.
        refs = vapply(
          seq_along(frames_render),
          function(i) {
            nm <- if (length(models) == length(frames_render)) {
              names(models)[i]
            }
            if (length(nm) && !is.na(nm) && nzchar(nm)) {
              nm
            } else {
              .model_ref(frames_render, i)
            }
          },
          character(1)
        ),
        digits = digits,
        fit_digits = fit_digits,
        ic_digits = ic_digits,
        p_digits = p_digits,
        decimal_mark = decimal_mark,
        # The models of the call, not the columns: the categories of one
        # multinomial model are one model.
        several = n_models > 1L,
        labels = var_labs$terms
      ),
      footer_parts$missing
    )
  }
  # An interval in one cell has no bound in a column of its own: no output
  # heads one "LL" or "UL", so no note defines them.
  if (!identical(ci_layout, "split")) {
    footer_parts$abbreviation_items_bounds <- footer_parts$abbreviation_items
  }

  # "none" + flat: silent information loss flag. Inform-level
  # message (not a warning), once per call. Reference convention
  # must be carried by the surrounding article / caption. Only
  # emitted when at least one factor was detected (otherwise
  # there's nothing to be silent about).
  # Phase 0c sub-step C5: factor-detection scan now reads from frames
  # directly. Frame coefs have parent_var = term for non-factor predictors
  # (no NA fallback), so the "any factor" test is parent_var != term on
  # any non-intercept row.
  if (
    identical(reference_style, "none") &&
      identical(factor_layout, "flat") &&
      any(vapply(
        frames_render,
        function(f) {
          coefs <- f$coefs
          !is.null(coefs) &&
            nrow(coefs) > 0L &&
            any(coefs$parent_var != coefs$term & coefs$term != "(Intercept)")
        },
        logical(1)
      ))
  ) {
    spicy_inform(
      c(
        paste0(
          "`reference_style = \"none\"` with `factor_layout = ",
          "\"flat\"`: reference levels are not displayed anywhere."
        ),
        "i" = paste0(
          "State the reference convention in the surrounding ",
          "text or table caption."
        )
      ),
      class = "spicy_silent_reference",
      spicy_gather = .reg_gather(panel_req, "silent_reference")
    )
  }

  # A table of models with different outcomes names them in its Outcome
  # row when its column headers are spicy's own: "Model 1", "Model 2", ...
  # for unlabeled models that share an outcome, or for the slots a
  # partly named list leaves unnamed. Unlabeled models whose outcomes
  # all differ are headed by those outcomes. Labels the caller gave to
  # every model (`model_labels`, or a name for each slot of `models`)
  # head the columns and win: the table names its models as the caller
  # did. A selection model beside another class keeps the row, which
  # names its selection variable. `outcome_labels` forces the row, and
  # `FALSE` keeps it out.
  if (is.null(outcome_labels) && n_models >= 2L) {
    dvs <- vapply(frames, function(f) f$info$dv %||% NA_character_, "")
    slot_names <- names(models)
    all_labeled <- !mn_exploded &&
      (!is.null(model_labels) ||
        (!is.null(slot_names) &&
          all(!is.na(slot_names) & nzchar(slot_names))))
    if (
      length(unique(dvs)) > 1L &&
        (sel_mixed ||
          (!all_labeled &&
            (!is.null(named_model_labels) || anyDuplicated(dvs) > 0L)))
    ) {
      outcome_labels <- vapply(
        frames_render,
        function(f) f$info$dv_display %||% f$info$dv %||% NA_character_,
        ""
      )
    }
  } else if (sel_mixed && is.character(outcome_labels)) {
    # One label per model: the outcome group of a selection model takes
    # it, its selection group names the selection variable.
    sel_eq <- !duplicated(sel_owner)
    outcome_labels <- ifelse(
      sel_eq,
      outcome_labels[sel_owner],
      vapply(
        frames_render,
        function(f) f$info$dv_display %||% f$info$dv %||% NA_character_,
        ""
      )
    )
  }

  # ---- Render (Layer 3) --------------------------------------------------
  # Q1: model_labels precedence is explicit > names(list) > default.
  # Partial-name auto-fill: `list("Step 1" = m1, m2)` becomes
  # `c("Step 1", "Model 2")`. validate_models_input() rejects
  # duplicates but accepts partial naming since user intent is
  # unambiguous (named slots win, unnamed slots default). Resolved
  # above the footer build (`named_model_labels`) so the footer's
  # per-model lines cite the same labels.
  effective_model_labels <- if (mn_exploded) {
    # Columns layout: the "model" labels are the category spanners
    # (already outcome_labels-overridden); `model_labels` itself was
    # refused fail-fast up top.
    mn_spanners
  } else if (sel_mixed) {
    sel_labels
  } else {
    named_model_labels # NULL: render_regression_table generates "Model 1", ...
  }
  # The KEY of the interval header travels: the renderer words the header
  # in the language and the column name in English.
  ci_label_key <- .reg_ci_label_key(frames)
  # The rows and headers of the interactions, named from the labels of
  # their parts, after every label the user gave or the variables carry.
  inter_labs <- .reg_interaction_labels(
    aligned,
    var_labs$terms,
    grouped = identical(factor_layout, "grouped")
  )
  row_labs <- .reg_labels_on_rows(
    var_labs$terms,
    aligned,
    flat = identical(factor_layout, "flat")
  )
  row_labs <- c(
    row_labs,
    inter_labs[!names(inter_labs) %in% names(row_labs)]
  )
  if (length(row_labs) == 0L) {
    row_labs <- NULL
  }
  rendered <- render_regression_table(
    aligned,
    show_columns = show_columns,
    # Under `fit_stats_layout = "note"` the body has no row of them.
    show_fit_stats = if (identical(fit_stats_layout, "note")) {
      character(0)
    } else {
      show_fit_stats
    },
    model_labels = effective_model_labels,
    model_keys = if (sel_mixed) sel_keys else named_model_keys,
    reference_label = reference_label,
    reference_style = reference_style,
    factor_layout = factor_layout,
    stars = stars,
    ci_level = ci_level,
    ci_label_key = ci_label_key,
    digits = digits,
    p_digits = p_digits,
    effect_size_digits = effect_size_digits,
    fit_digits = fit_digits,
    ic_digits = ic_digits,
    decimal_mark = decimal_mark,
    align = align,
    labels = row_labs,
    outcome_labels = outcome_labels,
    title = title,
    # The note is set once the table is laid out, below.
    note = NA_character_,
    re_columns = re_columns_val,
    fit_only = fit_only,
    column_labels = column_labels,
    ci_layout = ci_layout,
    se_layout = se_layout,
    # A model shown in several column groups (a multinomial by category, a
    # selection model beside another class) takes its cell in the first.
    add_rows = .reg_add_rows_cells(
      add_rows,
      owner = if (mn_exploded) {
        rep(1L, length(model_ids_render))
      } else {
        sel_owner
      },
      digits = digits,
      decimal_mark = decimal_mark
    )
  )
  # The statistics set under their estimates (`"below"`) are named with
  # the sign that holds them, after the sentence of the standard errors:
  # read from the groups the table set (`col_meta$below`).
  footer_parts$inference <- c(
    build_below_footer_block(
      attr(rendered, "structured"),
      spicy_fmt(
        "header_ci_spanner",
        .ci_pct_display(ci_level, decimal_mark),
        spicy_str(ci_label_key)
      ),
      column_labels = column_labels
    ),
    footer_parts$inference
  )
  # The note defines only the abbreviations the table shows, in its cells,
  # its headers or its note: a column whose every cell is empty under the
  # layout drops its symbol (the interval of an aliased coefficient alone,
  # set below its estimate).
  shown_text <- c(
    .reg_shown_text(rendered, footer_parts),
    # The header of `partial_p` names one test, and a table of outcomes can
    # hold the p-values of both.
    if ("partial_p" %in% show_columns) {
      vapply(
        c(partial_f = "f", partial_chi2 = "chi2")[
          .partial_p_tests(aligned$coefs_aligned)
        ],
        function(id) .style_header(.abbrev_registry()[[id]]$symbol),
        character(1)
      )
    }
  )
  footer_parts$abbreviation_items <- .abbrev_items_shown(
    footer_parts$abbreviation_items,
    shown_text
  )
  footer_parts$abbreviation_items_bounds <- .abbrev_items_shown(
    footer_parts$abbreviation_items_bounds,
    shown_text,
    bounds = TRUE
  )
  # The note the family builds (the sentences of `note_add` before its
  # abbreviations), or the general note `note` types, under the lead-in,
  # `note_add` after it and the legend of the stars below, or none.
  full_footer_str <- .table_note(
    .compose_note_parts(footer_parts),
    note,
    note_add,
    note_source = note_source,
    probability = build_stars_footer_block(stars, decimal_mark)
  )
  attr(rendered, "note") <- full_footer_str
  # The same note with the bounds "LL" and "UL" of the intervals defined,
  # for the outputs that head them so (`.reg_bounds_note()`).
  bounds_parts <- footer_parts
  bounds_parts$abbreviation_items <- footer_parts$abbreviation_items_bounds
  bounds_footer_str <- .table_note(
    .compose_note_parts(bounds_parts),
    note,
    note_add,
    note_source = note_source,
    probability = build_stars_footer_block(stars, decimal_mark)
  )
  # The adjustment in the typed view, as the descriptive tables record it.
  # Inside `p_adjust_tables()`, the size of the family is that of the
  # coefficients' family over the tables.
  if (!identical(p_adjust, "none") && !fit_only) {
    fam_b <- .p_family_current()$families[["B"]]$m
    attr(rendered, "structured") <- .reg_struct_attach_p_adjust(
      attr(rendered, "structured"),
      aligned$coefs_aligned,
      p_adjust,
      stats::setNames(
        if (is.null(fam_b)) {
          .p_adjust_families(
            frames,
            show_columns,
            !is.null(resolve_stars_thresholds(stars))
          )$b_raw
        } else {
          rep(fam_b, length(model_ids))
        },
        model_ids
      ),
      show_columns
    )
  }
  # `ci_layout` sets out the intervals of the table: one with none shows
  # nothing of it.
  if (
    !identical(ci_layout, "split") &&
      length(attr(rendered, "structured")$ci_pairs) == 0L
  ) {
    .warn_ignored(
      "ci_layout",
      "when the table shows no interval",
      spicy_gather = .reg_gather(panel_req, "ci_layout", every = TRUE)
    )
  }
  # So does `se_layout` on a table that shows no standard error.
  if (
    !identical(se_layout, "column") &&
      !any(vapply(
        attr(rendered, "structured")$col_meta,
        function(m) isTRUE(m$token %in% .REG_SE_TOKENS),
        logical(1)
      ))
  ) {
    .warn_ignored(
      "se_layout",
      "when the table shows no standard error",
      spicy_gather = .reg_gather(panel_req, "se_layout", every = TRUE)
    )
  }
  .reg_warn_inline_orphans(
    attr(rendered, "structured"),
    ci_layout,
    se_layout,
    panel_req
  )
  # A table of outcomes heads its label column "Outcome": its rows are
  # its outcomes (.reg_stub_header(), read by every engine).
  if (
    any(vapply(
      frames,
      function(f) is.data.frame(f$info$extras$outcome_blocks),
      logical(1)
    ))
  ) {
    st <- attr(rendered, "structured")
    st$stub_label <- "row_outcome"
    attr(rendered, "structured") <- st
    attr(rendered, "spicy_plot") <- .reg_plot_outcome_measures(
      attr(rendered, "spicy_plot", exact = TRUE),
      frames
    )
  }
  # A fit-only table with no row at all. A token named in the call is
  # refused before, by .reg_check_requested_rows(), and every default
  # set holds `nobs`: no test reaches this guard, kept for a default
  # without a value. The block of the absorbed fixed effects counts: a
  # fit-only table that shows it alone has rows.
  if (fit_only && NROW(attr(rendered, "structured")$body) == 0L) {
    # nocov start
    spicy_abort(
      c(
        "None of the requested fit statistics is available for these models.",
        "i" = "Choose others with `show_fit_stats`; see ?table_regression_models."
      ),
      class = "spicy_empty_table"
    )
    # nocov end
  }
  # Stash the print-time padding as an attribute so the print
  # method can honor the call-site choice (and tooling like
  # `as.data.frame()` / broom continues to see the raw rendered
  # cells unchanged).
  if (!identical(bounds_footer_str, full_footer_str)) {
    attr(rendered, "spicy_bounds_note") <- bounds_footer_str
  }
  attr(rendered, "padding") <- as.integer(padding)
  attr(rendered, "fit_stats_layout") <- fit_stats_layout
  # What `table_stack()` labels an unnamed panel by: the title when the
  # caller typed it, else the outcome as the table names it, one per
  # model. The names must not open with "title" or "outcome", which
  # `attr()` would match partially for a table without those attributes.
  attr(rendered, "spicy_title_typed") <- title_typed
  attr(rendered, "spicy_outcome_display") <- vapply(
    frames,
    function(f) f$info$dv_display %||% f$info$dv %||% NA_character_,
    character(1)
  )
  # A table built with `outcome_labels = FALSE` takes no Outcome row in a
  # stack (`.stack_outcome_rows()`).
  if (outcome_row_off) {
    attr(rendered, "spicy_outcome_row") <- FALSE
  }
  # `add_rows` as given, for `attr(, "add_rows")` of the data frame.
  attr(rendered, "spicy_add_rows") <- add_rows
  # What `table_stack()` merges the note of a panel from: the parts the
  # note was composed of, the note the call typed (with its `note_add`),
  # and whether the call removed the note. The name must not open with
  # "note": `attr(x, "note")` matches partially, and would read this list
  # off a table whose note was removed.
  attr(rendered, "spicy_note_parts") <- c(
    footer_parts,
    list(
      typed = if (is.character(note)) {
        paste(c(note[nzchar(note)], note_add), collapse = " ")
      },
      suppressed = isFALSE(note)
    )
  )

  # ---- Output dispatch (Step 11) -----------------------------------------
  # `aligned_data` (not `aligned`): under the multinomial columns
  # layout the display alignment is the exploded pseudo-model one,
  # while tidy() / output = "long" read the original long frame
  # (as_structured() mirrors the display, via the rendered table).
  # The errors of the writers (a locked file, a template that is not
  # there) name this function, not the engine that raised them.
  .with_public_call(
    dispatch_regression_output(
      rendered = rendered,
      aligned = aligned_data,
      output = output,
      excel_path = excel_path,
      excel_sheet = excel_sheet,
      excel_append = excel_append,
      clipboard_delim = clipboard_delim,
      word_path = word_path,
      word_template = word_template,
      word_append = word_append,
      file = file,
      labels = row_labs
    ),
    public_call
  )
}

# A name of `labels` or `note_labels` that is no outcome, term label or
# coefficient name of the models warns, and is left out
# (`.warn_unknown_label_names()`), with the terms the models name. An
# interaction term label that names several rows ("wc:g3" for
# "wcyes:g3b" and "wcyes:g3c") labels none of them: it warns too, with
# its rows, unless the term heads them in the grouped layout (`grouped`),
# where it names the header. The side-by-side table and the driver of a stack check the
# names of all the models here. `terms`: the names `keep` and `drop` match
# (`.reg_filter_terms()`); the rows of a block ("s(age)", "rho") are
# labeled under them. The warning lists those `labels` accepts: a row
# named after its equation or outcome category ("selection: z", "b: x")
# under its term ("z", "x"), which labels its header.
.reg_warn_label_names <- function(
  models,
  frames,
  labels,
  note_labels,
  terms,
  grouped = TRUE
) {
  label_keys <- c(.reg_label_keys(models), .reg_frame_label_keys(frames))
  # A non-syntactic variable is named bare too (.reg_variable_labels()).
  ticked <- grepl("^`[^`]+`$", label_keys)
  label_keys <- c(
    label_keys,
    substr(label_keys[ticked], 2L, nchar(label_keys[ticked]) - 1L)
  )
  inter <- if (is.character(labels)) {
    .reg_interaction_rows(models, names(labels))
  }
  # In the grouped layout such a term heads its rows, and its label names
  # the header (`.reg_interaction_blocks()`).
  if (isTRUE(grouped) && length(inter) > 0L) {
    inter <- inter[!names(inter) %in% .reg_interaction_block_terms(models)]
  }
  several <- Filter(function(r) length(r) > 1L, inter)
  # A term whose rows are not found (a form of fixest's i() the parts do
  # not read, `i(f, i.z)`) labels nothing: it is named as matching nothing.
  label_keys <- setdiff(label_keys, names(inter)[lengths(inter) == 0L])
  if (length(several) > 0L) {
    one <- length(several) == 1L
    spicy_warn(
      c(
        sprintf(
          "`labels` names %s that %s several rows: %s.",
          if (one) "a term" else sprintf("%d terms", length(several)),
          if (one) "spans" else "span",
          paste(.quote_val(names(several)), collapse = ", ")
        ),
        "i" = paste(
          if (one) "It labels none of them." else "They label none of them.",
          "Label each row by its name."
        ),
        stats::setNames(
          vapply(
            names(several),
            function(k) {
              sprintf(
                "%s names %s.",
                .quote_val(k),
                paste(.quote_val(several[[k]]), collapse = ", ")
              )
            },
            character(1),
            USE.NAMES = FALSE
          ),
          rep("i", length(several))
        )
      ),
      class = "spicy_unknown_name"
    )
  }
  named <- ifelse(
    terms %in% label_keys,
    terms,
    sub("^.*?: ", "", terms, perl = TRUE)
  )
  .warn_unknown_label_names(
    c(
      label_keys,
      unlist(lapply(frames, function(f) {
        dv <- f$info$dv %||% NA_character_
        c(dv, .reg_bare_var(dv))
      }))
    ),
    labels,
    note_labels,
    hint = .reg_terms_sentence(named[named %in% label_keys])
  )
}


# The AME columns are requested and some models of the table fill them,
# while others (`empty`) are of a class or a fit without average marginal
# effects: their cells stay empty. Without a word, an empty cell read
# like a missing value of a computed AME. One warning per table names
# these models, with the reason when the frame knows it (the same reasons
# as the refusal of an AME column no model fills, above).
.warn_ame_columns_empty <- function(frames, models, panel, empty) {
  names_shown <- .model_display_names(models, panel)
  idx <- which(empty)
  reason <- function(fr) {
    fit <- attr(fr, "fit")
    cls <- fr$info$class %||% ""
    if (cls %in% c("coxph", "cph")) {
      paste0(
        "a Cox model has the RMST and risk-difference columns instead ",
        "(`\"rmst\"` with `tau = `, `\"risk_diff\"` with `at_time = `)."
      )
    } else if (identical(cls, "flexsurvreg")) {
      paste0(
        "the mean survival time of a parametric model extrapolates beyond ",
        "the follow-up and can be infinite. Use `\"rmst\"` with `tau = `, or ",
        "`\"risk_diff\"` with `at_time = `."
      )
    } else if (is_reml_glmmTMB_fit(fit)) {
      paste0(
        "under REML the delta method of the AME cannot perturb the fixed ",
        "effects. Refit with `REML = FALSE` to report the AME."
      )
    } else if (inherits(fit, "fixest") && .fixest_iv_without_exogenous(fit)) {
      paste0(
        "an instrumental-variables fit without an exogenous regressor: ",
        "the AME of each endogenous regressor would be 0. In a linear IV ",
        "model the AME of a regressor that enters linearly is its ",
        "coefficient."
      )
    } else if (.fixest_lean_fe(fr)) {
      paste0(
        "a fit with fixed effects and `lean = TRUE` keeps too little to ",
        "predict from. Re-estimate it with `lean = FALSE`."
      )
    } else if (inherits(fit, "fixest")) {
      paste0(
        "a GLM with fixed effects, whose AME cannot take into account ",
        "the uncertainty of the fixed effects, which are not estimated."
      )
    } else if (identical(cls, "plm")) {
      "the AME of a panel model with instruments is not computed."
    } else {
      fr$info$extras$ame_refused
    }
  }
  who <- sprintf(
    "%s (`%s`)",
    names_shown[idx],
    vapply(frames[idx], function(fr) fr$info$class %||% "?", character(1))
  )
  reasons <- lapply(frames[idx], reason)
  known <- !vapply(reasons, is.null, logical(1))
  one <- length(idx) == 1L
  lines <- vapply(
    which(known),
    function(k) paste0(who[k], ": ", reasons[[k]]),
    character(1)
  )
  spicy_warn(
    c(
      sprintf(
        "%s %s no average marginal effects: %s AME cells are left empty.",
        .fmt_and(who),
        if (one) "has" else "have",
        if (one) "its" else "their"
      ),
      stats::setNames(lines, rep("i", length(lines))),
      "i" = if (!all(known)) {
        sprintf(
          paste0(
            "No average-marginal-effects backend exists for %s (see ",
            "?table_regression_models, column AME)."
          ),
          .fmt_and(unique(paste0(
            "`",
            vapply(
              frames[idx[!known]],
              function(fr) fr$info$class %||% "?",
              ""
            ),
            "`"
          )))
        )
      }
    ),
    class = "spicy_fallback"
  )
}


# Display names for a list of fitted models: the name a model is given,
# positional "Model k" otherwise. Every warning that cites a
# model goes through here, and binds the result to `mod_labels` --
# never `labels`, the user's per-coefficient row-label vector still
# needed by the renderer downstream: shadowing it in a warning block
# once silently dropped every `labels =` override on mixed fits.
#
# `panel`, the request of a panel of a stacked table
# (R/regression_stacked.R): its one model takes the name the messages of
# the side-by-side table give it in the whole list.
.model_display_names <- function(models, panel = NULL) {
  if (!is.null(panel$name)) {
    return(panel$name)
  }
  # Slot by slot, as the column headers: a partly named list keeps the
  # names it gives and numbers the others.
  out <- paste("Model", seq_along(models))
  nms <- names(models)
  if (!is.null(nms)) {
    given <- !is.na(nms) & nzchar(nms)
    out[given] <- nms[given]
  }
  out
}

# The identifiers of the models of a list, `model_id` of the machine
# outputs: their names when all are named, "M<k>" otherwise.
.reg_model_ids <- function(models) {
  if (!is.null(names(models)) && all(nzchar(names(models)))) {
    names(models)
  } else {
    paste0("M", seq_along(models))
  }
}

# The position of model `i` in the messages: in the list for a panel of a
# stacked table, whose call sees its model alone; and the number of
# models the messages speak of.
.reg_model_index <- function(i, panel = NULL) {
  i + (panel$index %||% 1L) - 1L
}

.reg_model_count <- function(n_models, panel = NULL) {
  panel$n %||% n_models
}

# What a regression table shows, for the abbreviations its note keeps
# (`.abbrev_items_shown()`): the cells of `rendered`, the stub included,
# the header of each column as the console prints it, and the sentences
# of its note (`parts`, the parts of the note before the abbreviations).
.reg_shown_text <- function(rendered, parts) {
  struct <- attr(rendered, "structured", exact = TRUE)
  headers <- if (!is.null(struct$col_meta)) {
    vapply(
      names(rendered),
      function(nm) {
        .lookup_display_label(nm, struct$col_meta, .reg_stub_header(struct))
      },
      character(1)
    )
  }
  c(
    unlist(lapply(rendered, as.character), use.names = FALSE),
    names(rendered),
    headers,
    unlist(
      parts[c(
        "type",
        "what",
        "missing",
        "vcov",
        "inference",
        "definitions",
        "add",
        "source"
      )],
      use.names = FALSE
    )
  )
}

# Why the blocks of rows a frame has are not in the table: the arguments
# among `shown` that are FALSE, or "show_columns" when the call leaves out the
# "b" column that all of them fill (`b`). NULL when nothing hides them.
.reg_blocks_off <- function(frame, shown, b) {
  extras <- frame$info$extras
  has <- c(
    show_thresholds = NROW(extras$thresholds) > 0L,
    show_re = NROW(frame$info$random_effects$variance_components) > 0L,
    show_components = length(extras$component_blocks) > 0L ||
      NROW(extras$scale_effects) > 0L ||
      NROW(extras$error_terms) > 0L
  )
  off <- names(which(has & !shown[names(has)]))
  if (length(off) > 0L) {
    off
  } else if (!b && (any(has) || NROW(extras$smooth_terms) > 0L)) {
    "show_columns"
  }
}

# The row selection (`keep`, `drop`, `show_intercept = FALSE`) left no
# coefficient row: the models it emptied, and what emptied them. Every
# model of a table that reaches here, or the one model of a panel of a
# stacked table, whose driver gathers the panels it emptied.
.reg_abort_no_rows <- function(
  models,
  keep,
  drop,
  show_intercept,
  panel = NULL,
  hid_thresholds = FALSE,
  call = rlang::caller_env()
) {
  what <- c(
    if (!is.null(keep)) "`keep`",
    if (!is.null(drop)) "`drop`",
    if (isFALSE(show_intercept)) "`show_intercept = FALSE`",
    if (hid_thresholds) "`show_thresholds = FALSE`"
  )
  msg <- function(it) {
    c(
      sprintf(
        "%s %s no rows to show.",
        paste(it$names, collapse = ", "),
        if (length(it$names) > 1L) "have" else "has"
      ),
      "i" = sprintf(
        "%s left no coefficient row.",
        paste(what, collapse = " and ")
      ),
      if (!is.null(keep) || !is.null(drop)) {
        c(
          "i" = paste0(
            "Patterns match term names as in `stats::coef()`: choose the ",
            "rows so that one at least remains."
          )
        )
      },
      # Side by side, a model with no row keeps its fit statistics; a
      # panel is a table of its own.
      if (!is.null(panel)) {
        c("i" = "Each panel of a stacked table needs one row at least.")
      }
    )
  }
  items <- list(names = .model_display_names(models, panel))
  spicy_abort(
    msg(items),
    class = "spicy_empty_table",
    spicy_gather = .reg_gather(panel, "empty_rows", items, msg),
    call = call
  )
}

# How a message about one model names it: "model 2 (class glm)" among
# several, "this model class (`glm`)" in a table of one.
.reg_model_tag <- function(models, i, panel = NULL, cls = NULL, detail = NULL) {
  # `cls` names a fit the model stands for (one fit of a univariable
  # screen), `detail` follows the class (the family of a glm).
  what <- paste0(
    "`",
    cls %||% .fit_class(models[[i]]),
    "`",
    if (length(detail)) paste0(", ", detail)
  )
  if (.reg_model_count(length(models), panel) > 1L) {
    sprintf("model %d (class %s)", .reg_model_index(i, panel), what)
  } else {
    sprintf("this model class (%s)", what)
  }
}

# The RMST / risk-difference columns are computed for a `coxph`, a `cph`,
# a `svycoxph`, a `survreg` and a `flexsurvreg` fit (R/regression_survival_estimands.R). Every other class
# refuses them whatever the horizon, so the refusal comes before the
# request for `tau` or `at_time`: asking for a horizon the table then
# refuses sent the user round twice. A univariable screen answers for its
# fits later. The condition of a fit (a frailty term, strata of a
# survreg) is read with the fit, once the horizon is known.
.reg_refuse_estimand_class <- function(models, show_columns, panel = NULL) {
  if (!any(.ESTIMAND_TOKENS %in% show_columns)) {
    return(invisible(NULL))
  }
  for (i in seq_along(models)) {
    m <- models[[i]]
    if (inherits(m, "spicy_screen")) {
      next
    }
    if (inherits(m, "tobit")) {
      several <- .reg_model_count(length(models), panel) > 1L
      spicy_abort(
        c(
          sprintf(
            "RMST / risk-difference columns are not available for a tobit fit%s.",
            if (several) {
              sprintf(" (%s)", .model_display_names(models, panel)[i])
            } else {
              ""
            }
          ),
          "i" = "A tobit models a censored response, not a time to event.",
          "i" = .ESTIMAND_ENGINES_HINT
        ),
        class = "spicy_invalid_input"
      )
    }
    if (
      !inherits(m, c("coxph", "survreg", "flexsurvreg")) ||
        (inherits(m, "rms") && !inherits(m, "cph"))
    ) {
      .reg_abort_estimand_class(models, i, panel)
    }
  }
  invisible(NULL)
}

.reg_abort_estimand_class <- function(models, i, panel = NULL) {
  spicy_abort(
    c(
      sprintf(
        "RMST / risk-difference columns are not available for %s.",
        # A bundle of fits is named by its models, never by its class.
        if (inherits(models[[i]], "spicy_screen")) {
          .screen_models_label(models[[i]])
        } else {
          .reg_model_tag(models, i, panel)
        }
      ),
      "i" = .ESTIMAND_ENGINES_HINT
    ),
    class = "spicy_invalid_input"
  )
}

# The classes that have the RMST / risk-difference columns.
.ESTIMAND_ENGINES_HINT <- paste0(
  "They are computed by g-computation from a `survival::coxph`, ",
  "`rms::cph` or `survey::svycoxph` fit on right-censored single-record ",
  "data, or a ",
  "`survival::survreg` or `flexsurv::flexsurvreg` fit."
)

# `model_labels` beside a fully named list: the labels win (Q1), and the
# caller is told.
.reg_warn_both_labels <- function(model_labels, models) {
  if (
    !is.null(model_labels) &&
      is.list(models) &&
      !is.null(names(models)) &&
      all(nzchar(names(models)))
  ) {
    spicy_warn(
      c(
        paste0(
          "Both `names(models)` and `model_labels` were supplied; ",
          "the explicit `model_labels` takes precedence."
        ),
        "i" = "Drop one of the two to silence this warning."
      ),
      class = "spicy_ignored_arg"
    )
  }
  invisible(NULL)
}

# `exponentiate = TRUE` that no model applied: every link is identity or
# otherwise non-exponentiable. Keyed on the frames' own
# info$extras$exp_applied, so it covers classes with no stats::family()
# method (polr / clm / multinom / fixest / betareg / ...). Asked once the
# frames are built: by table_regression(), or for all the panels of a
# stack by its driver.
# The rows of a frame's coefficients that exp() reaches when the frame is
# exponentiated (`applied`, one flag or one per row): the B and beta rows
# with an estimate, never a reference row.
.reg_rows_exponentiated <- function(coefs, applied) {
  applied &
    coefs$estimate_type %in% c("B", "beta") &
    !(coefs$is_ref %in% TRUE) &
    !is.na(coefs$estimate)
}

# One value for the table warns when no model applied it (a TRUE meant for
# the logit of a table that also holds an lm is no mistake); one value per
# model warns for each model given TRUE that did not apply it, named by
# `model_names`.
.reg_warn_exponentiate_noop <- function(
  frames,
  exponentiate,
  model_names = NULL
) {
  applied <- vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$exp_applied),
    logical(1)
  )
  per_model <- length(exponentiate) > 1L
  if (per_model) {
    hit <- exponentiate %in% TRUE & !applied
    if (!any(hit)) {
      return(invisible(NULL))
    }
    frames <- frames[hit]
  }
  if (per_model || (isTRUE(exponentiate) && !any(applied))) {
    # A survreg distribution that models the time itself (extreme,
    # gaussian, logistic, t) is named, with why exp(B) is no time ratio.
    raw_time <- vapply(
      frames,
      function(fr) {
        identical(fr$info$class, "survreg") &&
          identical(fr$info$family$link, "identity")
      },
      logical(1)
    )
    dists <- unique(vapply(
      frames[raw_time],
      function(fr) as.character(fr$info$extras$distribution)[1L],
      character(1)
    ))
    dist_txt <- paste0("`dist = \"", dists, "\"`", collapse = " / ")
    # A selection model has a probit selection equation and a linear (or
    # probit) outcome equation: no link of it is an identity alone, and no
    # coefficient of it is a ratio.
    sel <- vapply(
      frames,
      function(fr) identical(fr$info$class, "selection"),
      logical(1)
    )
    spicy_warn(
      c(
        if (per_model) {
          sprintf(
            "`exponentiate = TRUE` has no effect on %s.",
            .fmt_and(model_names[hit] %||% paste("Model", which(hit)))
          )
        } else if (all(raw_time)) {
          paste0(
            "`exponentiate = TRUE` has no effect on a `survreg()` model ",
            "with ",
            dist_txt,
            "."
          )
        } else if (all(sel)) {
          "`exponentiate = TRUE` has no effect on a sample-selection model."
        } else {
          "`exponentiate = TRUE` has no effect on identity-link fits."
        },
        "i" = if (any(sel)) {
          paste0(
            "The selection equation of a sample-selection model is a probit ",
            "and its outcome equation is linear (a probit for a binary ",
            "outcome): exp(B) is no ratio on either, so its coefficients ",
            "stay on their own scale."
          )
        },
        "i" = if (any(raw_time)) {
          paste0(
            "With ",
            dist_txt,
            " the model is on the time scale, not the log-time scale: a ",
            "coefficient is a difference in time, and exp(B) is not a time ",
            "ratio. Time ratios come from a log-time distribution ",
            "(\"weibull\", \"lognormal\", \"loglogistic\")."
          )
        },
        "i" = if (!all(raw_time) && !all(sel)) {
          paste0(
            "exp() is only applied to fits whose coefficients are on a log / ",
            "logit scale (odds, rate, risk, hazard, or time ratios). Drop the ",
            "argument for identity-link (gaussian) fits."
          )
        }
      ),
      class = "spicy_ignored_arg"
    )
  }
  invisible(NULL)
}

# `re_scale`, `re_columns`, `re_test` or `re_ci` set away from its default
# on a table where no model has random effects: they act on the
# random-effects rows only, and none exists. Keyed on the frames' own
# variance components, not on the class, so clmm and the ordinal glmmTMB
# count. Asked once the frames are built: by table_regression(), or for
# all the panels of a stack by its driver. The values reach it raw and
# have already passed their validators.
.reg_warn_re_args_noop <- function(
  frames,
  re_scale,
  re_columns,
  re_test,
  re_ci
) {
  vals <- list(
    re_scale = .validate_re_scale(re_scale),
    re_columns = .validate_re_columns(re_columns),
    re_test = .validate_re_test(re_test),
    re_ci = .validate_re_ci(re_ci, list())
  )
  set <- c(
    re_scale = !identical(vals$re_scale, "sd"),
    re_columns = !setequal(vals$re_columns, c("est", "se", "ci")),
    re_test = !identical(vals$re_test, "none"),
    re_ci = !identical(vals$re_ci, "wald")
  )
  if (!any(set)) {
    return(invisible(NULL))
  }
  has_re <- vapply(
    frames,
    function(fr) {
      vc <- fr$info$random_effects$variance_components
      is.data.frame(vc) && nrow(vc) > 0L
    },
    logical(1)
  )
  if (any(has_re)) {
    return(invisible(NULL))
  }
  args <- vapply(
    names(vals)[set],
    function(a) paste0("`", a, " = ", deparse(vals[[a]]), "`"),
    character(1)
  )
  n <- length(args)
  args_txt <- if (n == 1L) {
    args
  } else {
    paste0(paste(args[-n], collapse = ", "), " and ", args[n])
  }
  spicy_warn(
    c(
      paste0(
        args_txt,
        if (n == 1L) " has" else " have",
        " no effect: no model in the table has random-effects rows."
      ),
      "i" = paste0(
        "The `re_*` arguments act on the random-effects rows of mixed ",
        "models. Drop ",
        if (n == 1L) "it" else "them",
        " for this table."
      )
    ),
    class = "spicy_ignored_arg"
  )
  invisible(NULL)
}

# `partial_type` given as a number, 2 or 3 (or "2", "3"), as car::Anova(),
# afex and lmerTest take it: the type it names, "II" or "III". Any other
# value is left to `spicy_match_arg()`.
.partial_type_numeral <- function(x) {
  if (
    length(x) == 1L &&
      (is.numeric(x) || is.character(x)) &&
      !is.na(x) &&
      as.character(x) %in% c("2", "3")
  ) {
    return(if (as.character(x) == "2") "II" else "III")
  }
  x
}

# ---- show_columns = "none" -------------------------------------------------

# The arguments that act on the coefficient rows or columns only: a
# fit-only table reaches none of them. `vcov`, `cluster` and `boot_n`
# join them without `nested = TRUE`, whose change tests under a robust
# or resampling variance (the "Wald" rows) are the one place they reach a
# fit statistic.
.REG_FIT_ONLY_IGNORED <- c(
  "ci_level",
  "ci_method",
  "df",
  "tau",
  "at_time",
  "standardized",
  "exponentiate",
  "ame_type",
  "ame_re",
  "partial_type",
  "p_adjust",
  "column_labels",
  "keep",
  "drop",
  "order",
  "show_intercept",
  "show_thresholds",
  "show_components",
  "intercept_position",
  "factor_layout",
  "reference_style",
  "reference_label",
  "fit_stats_layout",
  "ci_layout",
  "se_layout",
  "show_re",
  "re_scale",
  "re_columns",
  "re_test",
  "re_ci",
  "stars",
  "effect_size_digits"
)
.REG_FIT_ONLY_VCOV <- c("vcov", "cluster", "boot_n")

# The default of a formal of table_regression(): the first choice of an
# enumerated one, which `spicy_match_arg()` resolves it to.
.reg_formal_default <- function(arg) {
  def <- eval(formals(table_regression)[[arg]], baseenv())
  if (is.character(def) && length(def) > 1L && arg != "re_columns") {
    def[[1L]]
  } else {
    def
  }
}

# A fit-only table is laid out with the models in its columns and needs
# fit statistics to show.
.reg_fit_only_check <- function(
  layout,
  show_fit_stats,
  call = rlang::caller_env()
) {
  if (identical(layout, "stacked")) {
    spicy_abort(
      c(
        "`show_columns = \"none\"` does not combine with `layout = \"stacked\"`.",
        "i" = "Its models are its columns: drop `layout = \"stacked\"`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  if (
    isFALSE(show_fit_stats) ||
      (is.character(show_fit_stats) && length(show_fit_stats) == 0L)
  ) {
    spicy_abort(
      c(
        paste0(
          "`show_columns = \"none\"` shows the fit statistics alone, and ",
          "`show_fit_stats` removes them."
        ),
        "i" = "Leave `show_fit_stats` at its default, or name the statistics to show."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  invisible(NULL)
}

# The arguments a fit-only table ignores that the call typed with a value
# other than their default (`env`, the frame of table_regression();
# `typed`, the names of its call), in the order of the formals. One
# `spicy_ignored_arg` warning names them all; the caller sets them back
# to their defaults.
.reg_fit_only_ignored <- function(env, typed) {
  nested <- isTRUE(get("nested", envir = env))
  args <- c(.REG_FIT_ONLY_IGNORED, if (!nested) .REG_FIT_ONLY_VCOV)
  args <- intersect(names(formals(table_regression)), intersect(args, typed))
  differs <- vapply(
    args,
    function(a) {
      val <- get(a, envir = env)
      def <- .reg_formal_default(a)
      if (is.numeric(val) && is.numeric(def) && length(val) == length(def)) {
        return(!isTRUE(all.equal(val, def, check.attributes = FALSE)))
      }
      !identical(val, def)
    },
    logical(1)
  )
  args <- args[differs]
  if (length(args) == 0L) {
    return(character(0))
  }
  spicy_warn(
    c(
      sprintf(
        "`show_columns = \"none\"` shows no coefficient: %s %s ignored.",
        paste0("`", args, "`", collapse = ", "),
        if (length(args) > 1L) "are" else "is"
      ),
      "i" = if (any(args %in% .REG_FIT_ONLY_VCOV)) {
        paste0(
          "`vcov`, `cluster` and `boot_n` reach a fit statistic only through ",
          "the change tests of `nested = TRUE`."
        )
      }
    ),
    class = "spicy_ignored_arg"
  )
  args
}

# Information criteria compared across models fitted to different
# numbers of observations, or to different outcomes, compare nothing: a
# likelihood is a sum over the observations of one outcome. `nested =
# TRUE` refuses both; a fit-only table without it says so.
.REG_IC_TOKENS <- c(
  "aic",
  "aicc",
  "bic",
  "deviance",
  "log_lik",
  "elpd_loo",
  "looic",
  "waic",
  "qic",
  "qicu"
)

# The tokens of `tokens` that give a row for no frame: the test the
# fit-stat builders apply (`build_fit_stats_rows()`), read on the frames.
# `fixed_effects` and `n_groups` are blocks read outside the fit-stat
# columns; every other token is a value, and a row needs one model with
# it.
.reg_tokens_without_rows <- function(frames, tokens) {
  if (length(tokens) == 0L) {
    return(character(0))
  }
  shown <- vapply(
    tokens,
    function(tk) {
      any(vapply(
        frames,
        function(fr) {
          if (identical(tk, "fixed_effects")) {
            return(length(fr$info$extras$fixef_intercept) > 0L)
          }
          if (identical(tk, "n_groups")) {
            return(length(fr$info$n_groups) > 0L)
          }
          fs <- .compact_fit_stats_for_legacy(
            fr$info$fit_stats,
            "M",
            NA_character_,
            icc = fr$info$random_effects$icc %||% NA_real_,
            n_groups = fr$info$n_groups
          )
          tk %in% names(fs) && !is.na(fs[[tk]])
        },
        logical(1)
      ))
    },
    logical(1)
  )
  tokens[!shown]
}

# Why a token has no value, where the code fixes its domain: a sentence
# when no model of the table is of a class the token is computed for,
# NULL otherwise (a model of the domain without a value, or a token
# whose domain is not one list of classes). `fixed_effects` is the one
# token whose class gate runs before: its sentence is about the fit.
# The fit statistics a Firth or bias-reduced fit leaves without a value
# (R/regression_frame_logistf.R, R/regression_frame_brglm2.R).
.FIRTH_REFUSED_STATS <- c(
  "aic",
  "aicc",
  "bic",
  "log_lik",
  "deviance",
  "pseudo_r2_mcfadden",
  "pseudo_r2_nagelkerke",
  "r2_deviance"
)

# The fit statistics an mmrm fit does not define, and why.
.MMRM_NO_PARTITION <- paste0(
  "An mmrm fit models the covariance of the repeated measures without ",
  "random effects: its variance has no fixed and random parts for an ",
  "R-squared or an ICC to divide."
)
.MMRM_REFUSED_STATS <- list(
  sigma = paste0(
    "An mmrm fit has no single residual standard deviation: its covariance ",
    "structure gives each visit its variance, and `sigma()` of the fit ",
    "returns a number without that meaning."
  ),
  r2 = .MMRM_NO_PARTITION,
  adj_r2 = .MMRM_NO_PARTITION,
  r2_marginal = .MMRM_NO_PARTITION,
  r2_conditional = .MMRM_NO_PARTITION,
  icc = .MMRM_NO_PARTITION,
  weighted_nobs = paste0(
    "The weights of an mmrm fit are precision weights, whose sum is not a ",
    "number of observations."
  )
)

# The rows of a likelihood, which an instrumental-variable fit leaves
# empty, why, and the warning of a requested one that other models fill.
.IV_EMPTY_STATS <- "^(aic|aicc|bic)(_change)?$|^log_lik$"
.IV_NO_LIKELIHOOD <- paste0(
  "An instrumental-variable fit maximizes no likelihood: it has no ",
  "log-likelihood and no information criterion."
)
.reg_warn_iv_no_likelihood <- function(models, requested) {
  tokens <- grep(.IV_EMPTY_STATS, unique(requested), value = TRUE)
  iv <- which(vapply(models, .is_iv_fit, logical(1)))
  if (length(tokens) == 0L || length(iv) == 0L) {
    return(invisible(NULL))
  }
  what <- .token_msg("{Tokens} in `show_fit_stats` {have} no value for", tokens)
  spicy_warn(
    c(
      sprintf("%s %s.", what, paste("Model", iv, collapse = ", ")),
      "x" = .IV_NO_LIKELIHOOD
    ),
    class = "spicy_undefined_stat"
  )
}

.reg_token_domain_reason <- function(tk, models) {
  any_of <- function(cls) any(vapply(models, inherits, logical(1), cls))
  mixed <- c("merMod", "glmmTMB", "lme")
  # A Firth or bias-reduced fit does not maximize the likelihood, and its
  # two packages give one fit two different AIC.
  penalized <- any_of(c("logistf", "flic", "flac")) ||
    any(vapply(models, .is_bias_reduced, logical(1)))
  if (penalized && tk %in% .FIRTH_REFUSED_STATS) {
    return(paste0(
      "A Firth (logistf) or bias-reduced (brglmFit) fit does not maximize ",
      "the likelihood, and no fit statistic of a likelihood is shown for it.",
      if (tk %in% c("aic", "aicc", "bic")) {
        paste0(
          " Its packages give two different criteria: `extractAIC(fit)` of ",
          "a logistf fit, its penalized likelihood-ratio statistic plus 2 ",
          "df; `AIC(fit)` of a brglmFit fit, from the likelihood at its ",
          "bias-reduced estimates."
        )
      }
    ))
  }
  if (grepl(.IV_EMPTY_STATS, tk) && any(vapply(models, .is_iv_fit, NA))) {
    return(.IV_NO_LIKELIHOOD)
  }
  # An mmrm fit: no residual SD, no variance partition, precision weights.
  if (
    length(models) > 0L &&
      all(vapply(models, inherits, logical(1), "mmrm")) &&
      tk %in% names(.MMRM_REFUSED_STATS)
  ) {
    return(.MMRM_REFUSED_STATS[[tk]])
  }
  # A robust M-estimation fit (rlm, lmrob, glmrob) has no likelihood,
  # deviance or OLS R-squared: an lmrob fit has its robust R-squared
  # instead.
  robust <- any_of(.ROBUST_M_CLASSES)
  if (robust && tk %in% c(.FIRTH_REFUSED_STATS, "rmse")) {
    return(paste0(
      "A robust M-estimation fit (`rlm`, `lmrob`, `glmrob`) minimizes a ",
      "bounded loss, not a likelihood or a sum of squares: no statistic of ",
      "a likelihood, a deviance or a residual sum of squares exists for it."
    ))
  }
  if (any_of("lmrob") && tk %in% c("r2", "adj_r2")) {
    return(paste0(
      "An `lmrob` fit has the robust R-squared of Renaud and ",
      "Victoria-Feser instead: `\"r2_robust\"` and `\"adj_r2_robust\"`."
    ))
  }
  # A glmmTMB fit without a random effect among the mixed models, or with
  # random effects in its zero-inflation or its dispersion alone.
  no_random <- if (all(vapply(models, .no_random_effect, NA))) {
    elsewhere <- vapply(
      models,
      function(m) inherits(m, "glmmTMB") && .glmmTMB_has_re(m),
      logical(1)
    )
    sprintf(
      "`\"%s\"` is computed for a model with a random effect%s, and no model in the table has one.",
      tk,
      if (any(elsewhere)) " in its conditional part" else ""
    )
  }
  switch(
    tk,
    log_lik = paste0(
      "Quasi families, survey designs, GEE, two-stage least squares ",
      "and posterior fits are estimated without a maximized likelihood."
    ),
    weighted_nobs = {
      weighted <- vapply(
        models,
        function(m) {
          .is_design_fit(m) ||
            .has_real_weights(tryCatch(
              stats::weights(m),
              error = function(e) NULL
            ))
        },
        logical(1)
      )
      if (!any(weighted)) {
        paste0(
          "`\"weighted_nobs\"` is the weighted count of a model fitted with ",
          "weights or on a survey design."
        )
      }
    },
    n_events = if (!any_of(c("coxph", "cph"))) {
      "`\"n_events\"` counts the events of a Cox model."
    },
    # A panel model (plm): the R-squared each estimator reports
    # (.plm_fit_stats()).
    r2 = if (any_of("plm")) {
      paste0(
        "A random-effects or instrumented panel model has no R\u00B2 of ",
        "its own: the R\u00B2 plm reports for a random-effects model is ",
        "that of the quasi-demeaned regression, where Stata reports the ",
        "within, between and overall R\u00B2.",
        .plm_r2_remedy(models)
      )
    },
    adj_r2 = if (any_of("plm")) {
      paste0(
        "A within, random-effects or instrumented panel model has no ",
        "adjusted R\u00B2: plm's adjustment of the within R\u00B2 counts ",
        "the fixed effects as parameters.",
        .plm_r2_remedy(models)
      )
    },
    between_r2 = ,
    overall_r2 = {
      # A weighted panel model leaves these two R-squared empty
      # (.plm_fit_stats()): the reason names the weights.
      weighted <- any(vapply(
        models,
        function(m) inherits(m, "plm") && !is.null(.plm_weights(m)),
        logical(1)
      ))
      sprintf(
        paste0(
          "`\"%s\"` is an R\u00B2 of a panel model (plm) fitted by the ",
          "within, random-effects or between estimator%s."
        ),
        tk,
        if (weighted) {
          " without weights: it is not computed for a weighted fit"
        } else {
          ""
        }
      )
    },
    icc = if (!any_of(c(mixed, "plm"))) {
      paste0(
        "`\"icc\"` is computed for the mixed models of lme4, glmmTMB and ",
        "nlme, and for a panel model with one random effect."
      )
    } else if (!any_of("plm")) {
      no_random
    },
    r2_marginal = ,
    r2_conditional = if (!any_of(mixed)) {
      sprintf(
        "`\"%s\"` is computed for the mixed models of lme4, glmmTMB and nlme.",
        tk
      )
    } else {
      no_random
    },
    n_groups = if (
      !any_of(c(mixed, "clmm", "geeglm", "fixest", "mmrm", "plm"))
    ) {
      paste0(
        "`\"n_groups\"` counts the groups of a mixed model, a GEE or a ",
        "panel model, or the fixed effects absorbed by a fixest model or ",
        "by an estimatr model with `fixed_effects =`."
      )
    },
    # validate_class_appropriate_tokens() has refused a table without a
    # fixest model or an estimatr model with `fixed_effects =` before the
    # frames were built. The token is without a row here only when such a
    # model was fitted without fixed effects.
    fixed_effects = paste0(
      "`\"fixed_effects\"` lists the fixed effects a model absorbs, and no ",
      "model in the table absorbs any."
    ),
    r2_robust = ,
    adj_r2_robust = ,
    n_outliers = if (!any_of("lmrob")) {
      sprintf("`\"%s\"` is computed for `robustbase::lmrob()` fits.", tk)
    },
    eff_p = if (!any_of("svyglm")) {
      "`\"eff_p\"` is the effective number of parameters of a `svyglm()` design."
    },
    NULL
  )
}

# Every token the call names in `show_fit_stats` gives a row for at
# least one model of the table, or the call is refused. Run once the
# frames are built and the change statistics attached, where the values
# are known; the class gates of validate_class_appropriate_tokens() run
# before, with their own messages. A token left to its default is not
# checked: a default token without a value is skipped. `nested` is
# whether the table compares adjacent models (a nested list, or the
# stack of one). `pair_warnings` are the warnings of the pairs without a
# change test, held by the caller: their reasons go into the error, and
# the caller gives them when the call is not refused.
.reg_check_requested_rows <- function(
  models,
  frames,
  requested,
  nested,
  pair_warnings = list(),
  call = rlang::caller_env()
) {
  absent <- .reg_tokens_without_rows(frames, unique(requested))
  # The note of a pooled model says why its R-squared is missing.
  absent <- setdiff(
    absent,
    unlist(lapply(frames, function(f) names(f$info$extras$mi$no_r2)))
  )
  # Under a robust variance the Wald change rows answer a request for
  # the classical change test (insert_wald_change_tokens()).
  wald <- vapply(
    frames,
    function(fr) {
      any(vapply(
        fr$info$fit_stats[.NESTED_WALD_CHANGE_TOKENS],
        function(v) isTRUE(is.finite(scalar_or_na(v))),
        logical(1)
      ))
    },
    logical(1)
  )
  if (any(wald)) {
    absent <- setdiff(absent, c("f_change", "lrt_change"))
  }
  if (length(absent) == 0L) {
    return(invisible(NULL))
  }
  change <- intersect(absent, .NESTED_CHANGE_TOKENS)
  if (!nested && length(change) > 0L) {
    spicy_abort(
      c(
        sprintf(
          .token_msg(
            "{Tokens} in `show_fit_stats` %s adjacent models: {they} {need} `nested = TRUE` and at least two models.",
            change
          ),
          if (length(change) == 1L) "compares" else "compare"
        ),
        "i" = "Pass the models from the smallest to the largest, with `nested = TRUE`."
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  # The message `log_lik` had alone before the general check.
  if (identical(absent, "log_lik")) {
    spicy_abort(
      c(
        paste0(
          "Token `\"log_lik\"` in `show_fit_stats` needs a likelihood, and no ",
          "model in the table has one."
        ),
        "i" = .reg_token_domain_reason("log_lik", models)
      ),
      class = "spicy_invalid_input",
      call = call
    )
  }
  reasons <- lapply(absent, .reg_token_domain_reason, models = models)
  given <- !vapply(reasons, is.null, logical(1))
  by_pair <- !given & absent %in% .NESTED_CHANGE_TOKENS
  pair <- if (any(by_pair)) {
    unlist(lapply(pair_warnings, `[[`, "spicy_pair"))
  }
  given <- given | (by_pair & length(pair) > 0L)
  why <- unique(c(unlist(reasons), pair))
  screen <- any(vapply(
    frames,
    function(fr) isTRUE(fr$info$extras$fit_stats_display_blank),
    logical(1)
  ))
  spicy_abort(
    c(
      .token_msg(
        "{Tokens} in `show_fit_stats` {have} no value for any model in the table.",
        absent
      ),
      if (any(given)) {
        stats::setNames(why, rep("i", length(why)))
      },
      if (screen) {
        c(
          "i" = paste0(
            "The univariable models of a screen show no fit statistic: ",
            "the rows are those of the multivariable model."
          )
        )
      },
      if (!all(given)) {
        c(
          "i" = paste0(
            "The `show_fit_stats` section of ?table_regression_tokens lists ",
            "the models each token is computed for."
          )
        )
      }
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# `show_columns = "df"` needs one coefficient of one model tested on a
# t distribution: a finite `df` on a B row of a frame, the value the
# column prints. A table of z tests (or of posteriors) would print an
# empty column, so the call is refused. `"ame_df"` reads the AME rows.
.reg_check_df_column <- function(
  models,
  frames,
  show_columns,
  call = rlang::caller_env()
) {
  # `ame_df` reads the AME rows the same way.
  tk <- intersect(c("df", "ame_df"), show_columns)
  type <- c(df = "B", ame_df = "ame")[tk]
  has_df <- vapply(
    tk,
    function(k) {
      any(vapply(
        frames,
        function(fr) {
          cf <- fr$coefs
          !is.null(cf$df) &&
            any(is.finite(cf$df[cf$estimate_type %in% type[[k]]]))
        },
        logical(1)
      ))
    },
    logical(1)
  )
  if (all(has_df)) {
    return(invisible(NULL))
  }
  tk <- tk[!has_df][[1L]]
  all_bayes <- length(models) > 0L &&
    all(vapply(models, inherits, logical(1), c("stanreg", "brmsfit")))
  # Models read by `fallback = "broom"`: broom::tidy() gives neither the
  # degrees of freedom nor the distribution of its tests.
  tidier <- .FALLBACK_TIDIERS[["broom"]]
  all_fallback <- length(frames) > 0L &&
    all(vapply(
      frames,
      function(fr) identical(fr$info$extras$fallback, tidier),
      logical(1)
    ))
  all_rank <- length(frames) > 0L &&
    all(vapply(
      frames,
      function(fr) identical(fr$info$extras$se_method, "rank"),
      logical(1)
    ))
  head <- sprintf(
    "Token `\"%s\"` in `show_columns` has no value for any model in the table: ",
    tk
  )
  spicy_abort(
    c(
      if (all_bayes) {
        paste0(head, "a posterior has no test.")
      } else if (all_fallback) {
        paste0(head, sprintf("`%s` returns no degrees of freedom.", tidier))
      } else if (all_rank) {
        paste0(
          head,
          "`vcov = \"rank\"` gives confidence intervals only, without a test."
        )
      } else {
        paste0(head, "its tests are z tests, which have no degrees of freedom.")
      },
      # The AME is tested on the distribution of the coefficients it
      # depends on (.ame_reference_df()).
      "i" = if (identical(tk, "ame_df")) {
        paste0(
          "The column gives the degrees of freedom of the t tests of the ",
          "AME, those of a model whose coefficients are tested on a t ",
          "distribution."
        )
      } else {
        paste0(
          "The column gives the degrees of freedom of t tests (`lm`, a ",
          "`glm` whose dispersion is estimated, `nlme::lme`, a survey ",
          "design, a cluster-robust `vcov = \"CR2\"`, ...)."
        )
      }
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# `show_columns = "n"`, `"r2"` and `"adj_r2"` print the sample size and
# the R^2 of each univariable model of a screen (on the first row of its
# block). An ordinary model has one of each, a fit statistic: the column
# would be empty and the renderer drops it, so the call is refused.
.reg_check_n_column <- function(
  frames,
  show_columns,
  call = rlang::caller_env()
) {
  col <- c(n = "n_obs", r2 = "r2", adj_r2 = "adj_r2")
  tk <- intersect(names(col), show_columns)
  has <- vapply(
    tk,
    function(k) {
      any(vapply(
        frames,
        function(fr) any(!is.na(fr$coefs[[col[[k]]]])),
        logical(1)
      ))
    },
    logical(1)
  )
  if (all(has)) {
    return(invisible(NULL))
  }
  tk <- tk[!has][[1L]]
  is_n <- identical(tk, "n")
  spicy_abort(
    c(
      sprintf(
        paste0(
          "Token `\"%s\"` in `show_columns` has no value for any model in ",
          "the table: the column gives the %s of each univariable model of ",
          "`table_regression_uv()`."
        ),
        tk,
        if (is_n) "sample size" else "R\u00B2"
      ),
      "i" = if (is_n) {
        paste0(
          "The sample size of a model is the fit statistic `\"nobs\"` of ",
          "`show_fit_stats`, its number of events `\"n_events\"` there ",
          "(Cox) or in `show_columns` (binary outcome)."
        )
      } else {
        sprintf(
          "The %s of a model is the fit statistic `\"%s\"` of `show_fit_stats`.",
          if (identical(tk, "r2")) "R\u00B2" else "adjusted R\u00B2",
          tk
        )
      }
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

.reg_warn_ic_not_comparable <- function(models, frames, show_fit_stats) {
  ic <- intersect(show_fit_stats, .REG_IC_TOKENS)
  if (length(ic) == 0L) {
    return(invisible(NULL))
  }
  # The models whose cell is not empty: the others are compared to nothing.
  has <- vapply(
    frames,
    function(fr) length(.reg_tokens_without_rows(list(fr), ic)) < length(ic),
    logical(1)
  )
  models <- models[has]
  frames <- frames[has]
  if (length(models) < 2L) {
    return(invisible(NULL))
  }
  # A model read by its tidier has the count of its frame: its class may
  # have no nobs().
  n <- vapply(
    seq_along(models),
    function(i) {
      if (is.null(frames[[i]]$info$extras$fallback)) {
        .spicy_nobs(models[[i]])
      } else {
        frames[[i]]$info$n_obs
      }
    },
    numeric(1)
  )
  nev <- vapply(models, .spicy_nevent, numeric(1))
  nev <- nev[!is.na(nev)]
  dv <- vapply(
    frames,
    function(f) f$info$dv %||% NA_character_,
    character(1)
  )
  differ <- c(
    if (length(unique(n)) > 1L) {
      sprintf(
        "different numbers of observations (n = %s)",
        paste(format(n, big.mark = ",", trim = TRUE), collapse = ", ")
      )
    },
    if (length(unique(nev)) > 1L) {
      sprintf(
        "different numbers of events (%s)",
        paste(format(nev, big.mark = ",", trim = TRUE), collapse = ", ")
      )
    },
    if (length(unique(dv)) > 1L) {
      sprintf("different outcomes (%s)", paste(unique(dv), collapse = ", "))
    }
  )
  if (length(differ) == 0L) {
    return(invisible(NULL))
  }
  spicy_warn(
    c(
      sprintf(
        "%s compared across models fitted to %s.",
        paste(vapply(ic, fit_stat_label, character(1)), collapse = ", "),
        paste(differ, collapse = " and to ")
      ),
      "i" = paste0(
        "An information criterion compares fits of one outcome on the same ",
        "observations: across these models, its differences are not ",
        "interpretable."
      )
    ),
    class = "spicy_caveat"
  )
  invisible(NULL)
}
