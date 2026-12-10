# ---------------------------------------------------------------------------
# as_regression_frame() method for a glm fitted by brglm2::brglmFit().
#
# The fit is a glm: its coefficient rows, its Wald tests (z for every
# family, as summary.brglmFit() reports them) and its AME take
# the glm path. What is its own: the title names the estimator of its
# `type`, and no quantity of a likelihood ratio is shown, since the fit
# does not maximize the likelihood (`type = "ML"` excepted, which is a
# glm in every respect):
#   * the log-likelihood, the deviance, AIC, AICc and BIC are evaluated
#     at estimates that are not those of maximum likelihood;
#   * the null deviance is that of the null model fitted by the same
#     `type` (?brglmFit, "The null deviance is evaluated based on the
#     fitted values using the method specified by the type argument"), so
#     McFadden's, Nagelkerke's and the deviance R-squared are not the
#     ratios they are defined as;
#   * the change test of `nested = TRUE` is refused, and the term-level
#     `partial_chi2` is the Wald test of the covariance matrix of the fit.
# Tjur's R-squared, a difference of mean fitted probabilities, depends on
# no likelihood and stays available on request.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `brglmFit` fits
#' (`glm(method = brglm2::brglmFit)`).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.brglmFit <- function(fit, ...) {
  .check_brglm2_available()
  # brmultinom() and bracl() fits, which carry the class "brglmFit", are
  # refused by as_regression_frame.lm() (.inherited_subclass_reason()).
  frame <- as_regression_frame.lm(fit, ...)
  type <- .brglm_type(fit)
  if (identical(type, "ML")) {
    return(frame)
  }
  fs <- frame$info$fit_stats
  for (k in .BRGLM_LIKELIHOOD_STATS) {
    if (!is.null(fs[[k]])) {
      fs[[k]] <- NA_real_
    }
  }
  if (is.list(fs$pseudo_r2)) {
    fs$pseudo_r2$mcfadden <- NA_real_
    fs$pseudo_r2$nagelkerke <- NA_real_
  }
  frame$info$fit_stats <- fs
  frame$info$supports$nested_lrt <- FALSE
  fam <- frame$info$family
  # "AS_mixed", the default, reduces the mean bias of the coefficients and
  # the median bias of the dispersion: for a family whose dispersion is
  # fixed (binomial, Poisson) it is "AS_mean", estimates and variance
  # alike, and is named so ("mixed" beside "regression" reads as a mixed
  # model).
  if (identical(type, "AS_mixed") && fam$family %in% c("binomial", "poisson")) {
    type <- "AS_mean"
  }
  frame$info$extras$title_prefix <- .brglm_title_prefix(
    frame$info$extras$title_prefix,
    type
  )
  frame$info$extras$firth_predictions <- identical(fam$family, "binomial") &&
    identical(fam$link, "logit") &&
    type %in% c("AS_mean", "MPL_Jeffreys")
  validate_regression_frame(frame)
  frame
}


.check_brglm2_available <- function() {
  if (!spicy_pkg_available("brglm2")) {
    spicy_abort(
      c(
        "Cannot extract a regression frame from a brglmFit fit without `brglm2`.",
        "i" = "Install brglm2: `install.packages(\"brglm2\")`."
      ),
      class = "spicy_missing_pkg"
    )
  }
}


# The fit statistics of a likelihood, which a bias-reduced fit does not
# maximize (the header of this file).
.BRGLM_LIKELIHOOD_STATS <- c(
  "pseudo_r2_mcfadden",
  "pseudo_r2_nagelkerke",
  "r2_deviance",
  "AIC",
  "aic",
  "AICc",
  "aicc",
  "BIC",
  "bic",
  "deviance",
  "log_lik"
)

# The estimator of a brglmFit fit: its `type`, "AS_mixed" by default.
.brglm_type <- function(fit) {
  fit$type %||% fit$control$type %||% "AS_mixed"
}

# TRUE for a glm fitted by brglmFit with a type other than maximum
# likelihood.
.is_bias_reduced <- function(fit) {
  inherits(fit, "brglmFit") && !identical(.brglm_type(fit), "ML")
}

# The title of a bias-reduced glm: the title of its family and link,
# followed by the estimator of its type, as ?brglmFit names it. An
# unknown type keeps its own name.
.brglm_title_prefix <- function(prefix, type) {
  what <- switch(
    type,
    AS_mean = "mean bias reduction",
    AS_mixed = "mixed bias reduction",
    AS_median = "median bias reduction",
    MPL_Jeffreys = "Jeffreys-prior penalty",
    correction = "bias correction",
    type
  )
  paste0(prefix, " (", what, ")")
}
