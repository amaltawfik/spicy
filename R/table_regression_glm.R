#' Generalized linear models in table_regression()
#'
#' @description
#' [table_regression()] reads the models of `stats::glm()` with any family
#' and link, the negative binomial models of `MASS::glm.nb()`, the
#' bias-reduced fits of `glm(method = brglm2::brglmFit)`, the Firth
#' logistic regressions of `logistf::logistf()` with their `flic()` and
#' `flac()` corrections, the robust fits of `robustbase::glmrob()`, and the
#' `rms::Glm()` and `rms::lrm()` fits. The coefficients fill the rows on
#' the scale of the link, or as ratios under `exponentiate = TRUE`. The AME
#' columns give effects on the scale of the response. Linear models, `lm()`
#' and its relatives, are on [table_regression_lm].
#'
#' Robust regression by M-estimation, `glmrob()`, is on this page. The
#' robust standard errors of a `glm` or a `glm.nb` fit are the `vcov`
#' argument. `estimatr::lm_robust()` is on [table_regression_lm]. Other
#' models have their own pages: instrumental variables
#' ([table_regression_iv]), quantile regression
#' ([table_regression_quantile]), panel and fixed-effects models, the
#' generalized linear models of `fixest` included
#' ([table_regression_panel]), tobit models ([table_regression_tobit]) and
#' the families of `VGAM::vglm()` ([table_regression_vglm]).
#'
#' @section Usage:
#' `r spicy:::.render_family_usage("Generalized linear")`
#'
#' This family has no argument of its own. The other arguments are
#' documented in [table_regression()]; the values they take for generalized
#' linear models are listed below.
#'
#' @section Arguments:
#' \describe{
#'   \item{`vcov`, `cluster`}{`r spicy:::.render_family_arg("Generalized linear", "vcov")`
#'     `"classical"` alone is the variance of the fit. See
#'     `r spicy:::.sec_link("Standard errors, degrees of freedom and intervals")`.}
#'   \item{`ci_method`}{`r spicy:::.render_family_arg("Generalized linear", "ci_method")`
#'     `"profile"` gives the profile-likelihood intervals of a `glm`. A
#'     `logistf` fit shows the profile intervals it computed under `"wald"`
#'     too.}
#'   \item{`df`}{`r spicy:::.render_family_arg("Generalized linear", "df")`}
#'   \item{`standardized`}{`r spicy:::.render_family_arg("Generalized linear", "standardized")`
#'     The outcome of a model with the identity link that is Gaussian, or
#'     `quasi()` with a constant variance, is standardized, as that of the
#'     same `lm()`. The outcome of any other
#'     model is not, except under `"pseudo"`, which uses the latent outcome
#'     of a binomial model and gives no value for another family, with a
#'     warning. See
#'     `r spicy:::.sec_link("Standardized coefficients", "table_regression")` in
#'     [table_regression()].}
#'   \item{`exponentiate`}{`r spicy:::.render_family_arg("Generalized linear", "exponentiate")`
#'     See `r spicy:::.sec_link("Exponentiated coefficients")`.}
#'   \item{`show_columns`}{`r spicy:::.render_family_arg("Generalized linear", "show_columns")`}
#'   \item{`show_fit_stats`}{`r spicy:::.render_family_arg("Generalized linear", "show_fit_stats")`
#'     See `r spicy:::.sec_link("Fit statistics")`.}
#'   \item{`nested`}{`r spicy:::.render_family_arg("Generalized linear", "nested")`
#'     The added terms are tested by a likelihood-ratio chi-square, or by an
#'     F when the dispersion is estimated, and by a Wald test under a robust
#'     `vcov`. See
#'     `r spicy:::.sec_link("Hierarchical (nested) model comparison", "table_regression")`
#'     in [table_regression()].}
#' }
#'
#' @section Engines:
#' `r spicy:::.render_supported_models_md("Generalized linear")`
#'
#' AME: whether the average-marginal-effects columns are available.
#' Exponentiate: what `exponentiate = TRUE` gives, by link. Blocks: the
#' labeled blocks of rows the class adds below its coefficients. vcov: the
#' values of `vcov` the class accepts. The same rows are returned by
#' `subset(table_regression_models(), family == "Generalized linear")`.
#'
#' @section What the table shows:
#' **Coefficient rows.** One row per coefficient, on the scale of the link:
#' log-odds for a logit, log of the mean for a log link. Factors have the
#' header, reference and level rows described in [table_regression_lm]. The
#' title names the model by its family, and by its link for a binomial
#' model ("Logistic regression", "Probit regression").
#'
#' **AME.** On the scale of the response: a change in probability for a
#' binomial model, in the expected count for a count model, in the mean
#' for a continuous outcome. `exponentiate` leaves it as it is. See
#' `r spicy:::.arg_link("ame_type", "table_regression")` in [table_regression()]
#' for the quantity reported.
#'
#' **Term tests.** A `glm` whose dispersion is fixed (binomial, Poisson)
#' and a `glm.nb` fit have `"partial_chi2"`, the likelihood-ratio
#' chi-square of each term. A `glm` whose dispersion is estimated
#' (gaussian, Gamma, inverse Gaussian, Tweedie and the quasi families) has
#' `"partial_f"` instead. Each is refused where the other applies. Under a
#' robust `vcov` both are Wald tests on that matrix. `"partial_p"` gives
#' the p-value, and a factor has one test, on its header row. See
#' [table_regression_tokens].
#'
#' **Collinearity.** `"vif"` gives the variance inflation factor of each
#' term, whatever `vcov`. See [table_regression_tokens].
#'
#' **Events.** `"n_events"` shows the events and the total of each level
#' (`130/598`) for a binomial `glm`, bias-reduced or not.
#'
#' **Fit statistics.** See `r spicy:::.sec_link("Fit statistics")` below.
#'
#' @section Exponentiated coefficients:
#' `r spicy:::.sec_anchor("Exponentiated coefficients")`
#' Under `exponentiate = TRUE` the family and the link give the header:
#'
#' | Family | Link | Header |
#' |---|---|---|
#' | binomial, quasi-binomial | logit | OR, odds ratio |
#' | binomial | log | RR, risk ratio |
#' | binomial | cloglog | HR, hazard ratio in grouped time |
#' | Poisson, quasi-Poisson, negative binomial | log | IRR, incidence rate ratio |
#' | Gamma | log | MR, ratio of means |
#' | other families | log | exp(B) |
#'
#' A quasi-binomial model under the log or cloglog link is headed exp(B)
#' too. An identity link has nothing to exponentiate: the coefficients stay
#' as they are, with a warning. Any other link (probit, cauchit, sqrt, the
#' inverse link that is the default of `Gamma()`) is refused, since the
#' exponential of its coefficients is no ratio. The note names what the
#' exponentiated intercept estimates, such as the baseline odds.
#'
#' @section Standard errors, degrees of freedom and intervals:
#' `r spicy:::.sec_anchor("Standard errors, degrees of freedom and intervals")`
#' The B and the AME of a `glm` or `glm.nb` fit share the same reference
#' distribution:
#' \itemize{
#'   \item `"classical"` and `"HC0"` to `"HC5"`: the test `summary()` of
#'     the model reports. It is z when the dispersion is fixed (binomial,
#'     Poisson, `MASS::glm.nb`), and t on the residual degrees of freedom
#'     when it is estimated (gaussian, Gamma, inverse Gaussian, Tweedie,
#'     `negative.binomial(theta)` and the quasi families).
#'   \item `"CR0"` to `"CR3"`: t with Satterthwaite-corrected df, for the B
#'     by [clubSandwich::coef_test()] (Pustejovsky & Tipton 2018). The AME
#'     is computed by marginaleffects under the same variance, and each row
#'     is the delta-method contrast of the coefficients (the Jacobian of
#'     the AME, from which marginaleffects computes the SE), tested by
#'     [clubSandwich::linear_contrast()] with its own Satterthwaite df,
#'     whatever the formula. A row whose df cannot be computed falls back
#'     to z, with a warning. The df differ from one row to the next:
#'     `show_columns = "df"` prints them in a column.
#'   \item `"bootstrap"` and `"jackknife"`: z.
#' }
#' `df` replaces them, for the B and the AME rows alike: `df = Inf` tests
#' the AME under `"CR1"` on z, as Stata's `margins` does after
#' `logistic, vce(cluster)`. The other classes are tested by z, except the
#' profile tests of `logistf` below.
#'
#' `"CR1S"` is refused: Stata's ML commands use a different convention
#' (`G/(G-1)` scaling, z), so the label would not match Stata output here.
#' `vcov = "CR1", df = Inf` gives that convention.
#'
#' For `MASS::glm.nb()` and `mgcv::gam(family = nb())`, the robust variance
#' is that of the generalized linear model: theta is held at its estimate
#' and the bread is the expected information, as for any `glm()`. A
#' `glmmTMB()` negative binomial model takes the sandwich of all its
#' parameters, dispersion included, with the observed information. The two
#' agree in large samples when the mean is correctly specified, and can
#' differ by a few percent in a given sample. The bootstrap and the
#' jackknife of a `glm.nb()` fit hold theta at its full-sample estimate
#' too. Stata's `nbreg, vce(bootstrap)` re-estimates it per replicate, so
#' the two conventions differ slightly.
#'
#' For the marginal effects of a `glm()` under a clustered variance, see
#' [Marginal effects under a clustered variance](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html#marginal-effects-under-a-clustered-variance)
#' in the article
#' [Robust, IV, quantile and panel regression tables](https://amaltawfik.github.io/spicy/articles/table-regression-robust.html).
#'
#' @section Fit statistics:
#' `r spicy:::.sec_anchor("Fit statistics")`
#' A `glm` shows by default n, the \eqn{R^2}{R^2} of its family and the
#' AIC. That \eqn{R^2}{R^2} is Tjur's and McFadden's for a logit on a
#' binary outcome, McFadden's for the other binomial models and for Poisson
#' ones, and the deviance \eqn{R^2}{R^2} for the continuous families. A
#' binary `rms::lrm()` fit has the rows of the logit. A
#' quasi family has no likelihood and shows n alone. A `glm.nb` fit
#' defaults to `r spicy:::.render_fit_stats_default("negbin")`; its
#' `"alpha"`, 1 / theta, is given on request. The dispersion rows of the
#' count models are described in [table_regression_counts]. Nagelkerke's
#' \eqn{R^2}{R^2} is given on request for the models with McFadden's.
#' See
#' `r spicy:::.sec_link("R-squared of glm and categorical models", "table_regression")`
#' in [table_regression()],
#' and [table_regression_tokens] for every token of each class.
#'
#' @section Firth and bias-reduced regression:
#' A `logistf::logistf()` fit, and its `flic()` and `flac()` corrections,
#' shows the tests the fit computed: profile penalized likelihood p-values
#' and intervals by default, Wald with `pl = FALSE`, and no p or interval
#' for the coefficients `plconf` left out. The statistic column is then the
#' likelihood-ratio \eqn{\chi^2}{chi-squared} of each row on 1 df, headed
#' "LR \eqn{\chi^2}{chi-squared}", and `z` when every row is Wald.
#' `ci_level` must equal the level of the fit (`1 - alpha`). The standard
#' errors are those of the fit: the inverse Fisher information of the data
#' augmented by Firth's pseudo-observations (Puhr et al. 2017, section 2),
#' and of the augmented data of a `flac()` fit. The slopes of a `flic()`
#' fit, or of `logistf(flic = TRUE)`, are those of the Firth fit, row for
#' row. Its intercept has the standard error of the information at the
#' corrected predictions (Puhr et al. 2017, section 2) and is tested by Wald
#' on it: its standard error and p-value differ from those `summary()` of
#' the fit prints. A `flic()` fit is refused when its mean predicted
#' probability is not the proportion observed, as with `flic()` and an
#' offset, or with `logistf(flic = TRUE)` and case weights
#' (logistf 1.26.1). A FLIC or FLAC fit of a formula without an intercept is
#' refused too. `flac()` leaves an offset out of the fit it returns, and a
#' warning says so. `"partial_chi2"` is the penalized likelihood-ratio test
#' of each term (`logistf::logistftest()`, as `drop1()`): Type II tests a
#' term in the model without its interactions, Type III with them kept,
#' factors coded to sum to zero. A `flic()` or `flac()` fit has no
#' `"partial_chi2"`. By default the fit statistics are `nobs` alone, since
#' the penalized log-likelihood is not a log-likelihood; Tjur's
#' \eqn{R^2}{R^2} is given on request. `nested`, `standardized = "refit"`, a
#' robust `vcov` and `df` are refused.
#'
#' A `glm(method = brglm2::brglmFit)` fit is a glm whose title names the
#' estimator of its `type` (Firth's mean bias reduction is `"AS_mean"`).
#' The default `"AS_mixed"` is named mean bias reduction for a binomial
#' or Poisson family, whose dispersion is fixed: its estimates are those
#' of `"AS_mean"`. Unless `type = "ML"`, the fit statistics and tests that
#' rest on the likelihood are refused (AIC, BIC, McFadden's and
#' Nagelkerke's \eqn{R^2}{R^2}, the deviance \eqn{R^2}{R^2}, `nested`),
#' Tjur's \eqn{R^2}{R^2} is given on request, and `"partial_chi2"` is a
#' Wald test. `"partial_f"` is refused. With `type = "ML"`, the F tests of a
#' family whose dispersion is estimated (`"partial_f"`, `"f_change"`) are
#' those of the same `glm()`. Every coefficient is tested by `z`.
#' `standardized = "refit"` refits with the same `type`.
#'
#' Under Firth's penalty the predicted probabilities are biased toward
#' 0.5, and so is the AME: the note says so. FLIC and FLAC correct them.
#' A `flic()` fit does not give the covariance of its intercept with its
#' slopes (Puhr et al. 2017, section 5): the standard errors of its AME take
#' the one of a maximum-likelihood logistic regression, at the corrected
#' predictions. The variance of the intercept that goes with it follows from
#' the one of the slopes of the Firth fit, and is not the square of the
#' standard error shown for the intercept. With about ten events or fewer,
#' the interval of the AME of a FLIC or FLAC fit contains the true value less
#' often than its level says: for a continuous predictor, 89 to 92% of the
#' time in simulations at the 95% level, against 94% for the Firth fit.
#' Firth (1993) and Heinze & Schemper (2002) give the method.
#'
#' @section Robust regression:
#' `robustbase::glmrob()` fits an estimator that resists outlying
#' observations. The title names the model ("Robust Poisson regression")
#' and the note names the psi function and its tuning constant. The
#' standard errors are those the fit carries, and the tests are z. The
#' table shows n alone below the coefficients: the estimator minimizes a
#' bounded loss, not a likelihood, so no AIC, BIC, log-likelihood or
#' deviance is shown for it, and its column shows a dash beside a model
#' that has one. A robust or resampled `vcov`, the term tests,
#' `standardized` and `nested` are refused, as are the AME of a
#' Bianco-Yohai fit (`method = "BY"` or `"WBY"`), which keeps no fitted
#' values. `MASS::rlm()` and `robustbase::lmrob()` are on
#' [table_regression_lm].
#'
#' @section Generalized linear models of rms:
#' An `rms::Glm()` fit has the layout of its `glm()` twin, and an
#' `rms::lrm()` fit of a binary outcome that of the logit. Their terms take
#' the spelling of `glm()`, and a spline (`rcs()`) is grouped under a
#' header. A `Glm` with an estimated dispersion keeps the z test rms gives
#' it, where its `glm` twin is tested on t. The two classes have no term
#' tests, no `standardized`, no `"n_events"` and no profile intervals.
#'
#' `"CR0"` comes from [rms::robcov()], which needs the fit's `x = TRUE,
#' y = TRUE`: without them the fit takes `"classical"` only. The prior
#' weights of an `lrm`, which `robcov()` leaves out, are counted. For a `Glm`
#' with an estimated dispersion, `"CR0"` is that of its `glm` twin, which
#' `robcov()` alone does not give. That sandwich has no small-sample factor,
#' so it is requested as `"CR0"`, and the other `CR*` tokens are refused
#' rather than mapped. A fit already passed through `robcov()` or
#' `bootcov()` keeps its variance, which the note names. A warning says
#' what is wrong with that variance. `robcov()` leaves out the weights of an
#' `lrm`, `bootcov()` those of an `lrm` or a `Glm`. For a `Glm` with an
#' estimated dispersion, `robcov()` takes two different values for it. A `Glm` whose offset was given as the `offset` argument is
#' fitted without it by \pkg{rms}, and a warning says so. A sequence that holds an `lrm` fit estimated with `penalty =` is
#' rendered side by side, without change statistics and with a warning: the
#' likelihood-ratio test is not valid for penalized estimates.
#'
#' An `lrm` fit with more than two outcome levels is a proportional-odds
#' model. Its `Thresholds` block and its AME per category are described on
#' [table_regression_ordinal].
#'
#' @seealso [table_regression()] for the arguments shared by all classes;
#'   [table_regression_models()] for the registry of supported classes and
#'   the other families; [table_regression_lm] for linear models;
#'   [table_regression_counts] for zero-inflated and hurdle models;
#'   [table_regression_survey] for `survey::svyglm()`; the
#'   [Publication-ready regression tables](https://amaltawfik.github.io/spicy/articles/table-regression.html)
#'   and
#'   [Regression tables for rms fits](https://amaltawfik.github.io/spicy/articles/table-regression-rms.html)
#'   articles.
#'
#' @references
#' Firth, D. (1993). Bias reduction of maximum likelihood estimates.
#' *Biometrika*, 80(1), 27-38. \doi{10.1093/biomet/80.1.27}
#'
#' Heinze, G. & Schemper, M. (2002). A solution to the problem of
#' separation in logistic regression. *Statistics in Medicine*, 21(16),
#' 2409-2419. \doi{10.1002/sim.1047}
#'
#' Puhr, R., Heinze, G., Nold, M., Lusa, L. & Geroldinger, A. (2017).
#' Firth's logistic regression with rare events: Accurate effect estimates
#' and predictions? *Statistics in Medicine*, 36(14), 2302-2317.
#' \doi{10.1002/sim.7273}
#'
#' Pustejovsky, J.E. & Tipton, E. (2018). Small-sample methods for
#' cluster-robust variance estimation and hypothesis testing in
#' fixed effects models. *Journal of Business & Economic
#' Statistics*, 36(4), 672-683. \doi{10.1080/07350015.2016.1247004}
#'
#' @examples
#' fit <- glm(smoking ~ age + sex + region, family = binomial,
#'            data = sochealth)
#' print(table_regression(fit, exponentiate = TRUE))
#'
#' # The likelihood-ratio test and the VIF of each term.
#' print(table_regression(fit,
#'                        show_columns = c("b", "partial_chi2", "partial_p", "vif")))
#'
#' \donttest{
#' # Changes in probability beside the odds ratios.
#' if (requireNamespace("marginaleffects", quietly = TRUE)) {
#'   print(table_regression(fit, exponentiate = TRUE,
#'                          show_columns = c("b", "ci", "ame", "ame_ci")))
#' }
#' }
#'
#' # Rate ratios of a negative binomial model.
#' if (requireNamespace("MASS", quietly = TRUE)) {
#'   fit_nb <- MASS::glm.nb(Days ~ Sex + Age, data = MASS::quine)
#'   print(table_regression(fit_nb, exponentiate = TRUE))
#' }
#'
#' @name table_regression_glm
NULL
