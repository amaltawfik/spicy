# Class-generic variance-covariance + coefficient-inference backbone,
# reused by every model class via table_regression() (and by
# table_continuous_lm()). Moved here from R/lm_compute.R: nothing below is
# lm-specific. Contents:
#   * compute_model_vcov(): vcov family dispatch -- classical / HC* (sandwich) /
#     CR* (clubSandwich, sandwich::vcovCL, the native Lin-Wei / robcov
#     path, or glmmTMB's own sandwich, by class) / bootstrap / jackknife.
#     The resamplers (compute_resample_vcov_*) refit lm/glm and so apply
#     only to those classes.
#   * compute_coef_inference(): single-coefficient inference; the reference
#     distribution (t vs z) follows the ESTIMATOR, not the fit class.
#   * compute_wald_test(): multi-coefficient Wald F / chi^2.
#   * compute_satt_df_per_coef(): clubSandwich Satterthwaite df map.

# Fits whose variance is fixed by a SAMPLING DESIGN, not by the working
# model: survey::svyglm() (Taylor linearization), its replicate-weights
# sibling svrepglm, svyolr and svycoxph. For these the design carries the
# strata, the clusters, the finite population correction and any
# calibration, and stats::vcov(fit) already IS the (design-)robust
# variance. Every other estimator in the vcov vocabulary re-derives a
# variance from the working model and therefore ignores the design --
# silently and by orders of magnitude, in both directions (see the guard
# in compute_model_vcov()). The replicate-weight siblings and the two
# non-glm classes are listed explicitly rather than relying on
# inheritance so the predicate reads as the statement it is: this is
# executable documentation, and `svrepglm` / `svrepcoxph` were already
# caught through their parents.
.is_design_fit <- function(fit) {
  inherits(
    fit,
    c("svyglm", "svrepglm", "svyolr", "svycoxph", "svrepcoxph")
  )
}

# A robust estimator that could not be computed is an ERROR, never a
# silent substitution.
#
# Until 0.13 both robust branches warned and returned stats::vcov(fit) --
# the CLASSICAL matrix. Nothing downstream was told: `vcov_kind` is set
# from the REQUESTED type where the frame is built, `.robust_vcov_label()`
# formats that same requested type, and the footer therefore announced
# "heteroskedasticity-robust (HC3)" over classical standard errors. A
# warning in the console does not travel with a saved table, an exported
# Word document or a knitted report; the mislabeled numbers do.
#
# The register recorded the public paths as safe by construction, because
# the estimator is validated against the class first. They were not: the
# validator checks the estimator, not the CLUSTER, so
# `table_regression(fit, vcov = "CR2", cluster = <vector with NAs>)`
# rendered a full table of classical standard errors under a
# cluster-robust footer. Two of the tests migrated with this change were
# pinning exactly that, one of them through the public API.
#
# The honest-label alternative -- return the classical matrix and flip
# every downstream label to "classical" -- would have to thread a flag
# through the frame builders of every class; the truth cannot travel from
# here on its own. Refusing keeps the guarantee where it can be enforced:
# what spicy labels robust IS robust.
# A cluster-robust token with one cluster among the observations the fit
# uses (glmmTMB and the vcovCL() classes).
.abort_single_cluster <- function(type, call = rlang::caller_env()) {
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` needs at least two clusters.", type),
      "x" = "The cluster has a single level in the rows the model uses.",
      "i" = paste0(
        "A cluster-robust variance is built from the variation between ",
        "clusters: cluster on a variable with at least two values."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# An lme whose design clubSandwich would rebuild with other contrasts than
# the fit's. clubSandwich 0.7.0 builds it as model.matrix(formula(fit),
# droplevels(data)): the contrasts of the session, never fit$contrasts, and
# droplevels() also strips those set on the data. With contrasts =
# list(A = contr.sum), its CR2 matrix mixes the treatment design with the
# sum-coded bread: the variance of neither parametrization, and
# coef_test() takes its df from the same design. Measured on a 30-cluster
# lme: SE(A1) 0.102 against 0.127 for the equivalent lmer fit, whose
# design clubSandwich reads from the fit. (gls has the same route but no
# robust vcov in spicy.) The predicate of the lme cell of .REG_VCOV.
.nlme_contrasts_differ <- function(fit) {
  dat <- .nlme_get_data(fit)
  same <- is.null(dat) ||
    tryCatch(
      {
        fml <- stats::formula(fit)
        x_fit <- stats::model.matrix(fml, dat, contrasts.arg = fit$contrasts)
        x_cs <- stats::model.matrix(fml, droplevels(dat))
        identical(dim(x_fit), dim(x_cs)) &&
          isTRUE(all.equal(x_fit, x_cs, check.attributes = FALSE))
      },
      error = function(e) TRUE
    )
  !same
}

.refuse_cr_nlme_contrasts <- function(fit, type) {
  if (!inherits(fit, "lme") || !.nlme_contrasts_differ(fit)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for this `%s` fit.",
        type,
        class(fit)[1L]
      ),
      "x" = paste0(
        "The fit uses other contrasts than the session default, and ",
        "`clubSandwich::vcovCR()` rebuilds its design with the default ",
        "ones: the variance would not match the coefficients."
      ),
      "i" = paste0(
        "Refit with the default contrasts, or set the same contrasts with ",
        "`options(contrasts = )` before calling."
      )
    ),
    class = "spicy_invalid_input"
  )
}

# An ivreg fit as vcovHC.default() reads it, in the class "spicy_ivreg" put
# in front of its own: the regressors and the hat values of the second
# stage, those of ivreg::ivreg() and estimatr::iv_robust(). The methods of
# the class "ivreg" are those of the package loaded last. AER's hat values
# are others, and 1 for every row when a coefficient is aliased.
#' @exportS3Method stats::model.matrix
#' @noRd
model.matrix.spicy_ivreg <- function(object, ...) {
  class(object) <- setdiff(class(object), "spicy_ivreg")
  stats::model.matrix(object, component = "projected")
}

#' @exportS3Method stats::hatvalues
#' @noRd
hatvalues.spicy_ivreg <- function(model, ...) {
  X <- stats::model.matrix(model, component = "projected")
  q <- qr(X * sqrt(model$weights %||% 1))
  Q <- qr.Q(q)[, seq_len(q$rank), drop = FALSE]
  stats::setNames(rowSums(Q^2), rownames(X))
}

# The names of the observations of leverage 1 of a fit, none for a class
# without hatvalues(), and the sentence that gives them.
.leverage_one <- function(fit) {
  h <- tryCatch(
    if (inherits(fit, "ivreg")) {
      hatvalues.spicy_ivreg(fit)
    } else {
      stats::hatvalues(fit)
    },
    error = function(e) NULL # nocov
  )
  one <- which(h > 1 - 1e-8)
  names(one) %||% as.character(one)
}

.leverage_one_msg <- function(obs, rest) {
  n <- length(obs)
  shown <- paste(utils::head(obs, 5L), collapse = ", ")
  sprintf(
    "%d observation%s (row%s %s%s) %s a leverage of 1%s%s.",
    n,
    if (n == 1L) "" else "s",
    if (n == 1L) "" else "s",
    shown,
    if (n > 5L) ", ..." else "",
    if (n == 1L) "has" else "have",
    if (startsWith(rest, ":")) "" else " ",
    rest
  )
}

# HC0 or HC1 with observations of leverage 1 (`one`).
.warn_leverage_one_small <- function(one, type) {
  spicy_warn(
    c(
      .leverage_one_msg(one, "and a residual of 0 whatever the data"),
      "i" = sprintf(
        paste0(
          "The %s standard error of a term that only one observation ",
          "defines, such as its dummy, is too small."
        ),
        type
      )
    ),
    class = "spicy_caveat"
  )
}

# An HC variance that is not finite. HC2 to HC5 divide the residual of
# each observation by a power of 1 - h, its leverage h: an observation of
# leverage 1 (a term that only it defines, a dummy of one row) gives 0 / 0,
# and sandwich::vcovHC() returns NaN for every coefficient with a warning
# (sandwich 3.1-3, checked 2026-12-18). The table showed no standard
# error: the base dropped the empty SE, CI and p columns of the console
# and of `output = "data.frame"`, the note still naming HC3; 0.14.1
# showed dashes. HC0 and HC1 do not divide by 1 - h and are computed.
.abort_hc_not_finite <- function(fit, type) {
  # A class without hatvalues() gets the generic message below. The count
  # only words the message: the refusal itself follows the non-finite
  # variance.
  one <- .leverage_one(fit)
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` could not be computed for this fit.", type),
      "x" = if (length(one) > 0L) {
        .leverage_one_msg(
          one,
          sprintf(
            paste0(
              ": %s divides the residuals by a power of 1 - h, and the ",
              "variance is not finite"
            ),
            type
          )
        )
      } else {
        # No class reached HC with a non-finite variance and no leverage
        # of 1 when this was written (lm and glm, 2026-12-18).
        "The variance is not finite." # nocov
      },
      "i" = if (length(one) > 0L) {
        paste0(
          "Use `vcov = \"HC1\"` or `vcov = \"HC0\"`, or refit without the ",
          "term that fits these observations exactly."
        )
      } else {
        "Use `vcov = \"classical\"` or another estimator." # nocov
      }
    ),
    class = "spicy_unsupported_vcov"
  )
}

# An lme that keeps no copy of its data (`keep.data = FALSE`, or a call
# without `data`). clubSandwich::vcovCR() rebuilds the design of the fit
# from that copy and stopped on it with its own words ("no applicable
# method for 'droplevels' applied to an object of class \"NULL\"",
# clubSandwich 0.7.1, checked 2026-12-18). The same model refitted with
# its data kept gives the estimator.
.refuse_cr_nlme_no_data <- function(fit, type) {
  if (!inherits(fit, "lme") || !is.null(fit[["data"]])) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for this `%s` fit.",
        type,
        class(fit)[1L]
      ),
      "x" = paste0(
        "The fit keeps no copy of its data (`keep.data = FALSE`, or no ",
        "`data` argument), and the cluster-robust variance rebuilds the ",
        "design of the model from that copy."
      ),
      "i" = "Refit with `data = ` and `keep.data = TRUE`, the default."
    ),
    class = "spicy_unsupported_vcov"
  )
}

# A multinom fitted on a matrix of counts (`cbind(a, b, c) ~ x`) has no
# `lev`: the scores of sandwich::estfun.multinom() take the categories
# from it, one per row, and vcovCL() stopped on "invalid 'ncol' value
# (< 0)" (sandwich 3.1-3, checked 2026-12-18). The same model fitted on
# one row per observation and category, the counts as weights, has the
# same coefficients, and its cluster scores, summed by cluster, are those
# of the rows of counts. Not so for `censored = TRUE`, whose rows hold the
# candidate categories of one observation.
.refuse_cr_multinom_counts <- function(fit, type) {
  if (!inherits(fit, "multinom") || !is.null(fit[["lev"]])) {
    return(invisible(NULL))
  }
  censored <- isTRUE(fit[["censored"]])
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for this `multinom` fit.",
        type
      ),
      "x" = paste0(
        "Its response is a matrix of ",
        if (censored) "candidate categories" else "counts",
        ", and the robust variance needs one category per row."
      ),
      "i" = if (!censored) {
        paste0(
          "Refit the model on one row per observation and category of ",
          "positive count, the category as response and the count as weights ",
          "(`weights = n`): the coefficients are the same, and `cluster` ",
          "takes one value per row of that fit."
        )
      }
    ),
    class = "spicy_unsupported_vcov"
  )
}

# ---- Rows of zero prior weight under a robust variance ---------------------
#
# A row of zero prior weight stays in the data of the fit without being an
# observation: the estimates are those of the same model fitted without
# it, and that fit is the reference of its robust variance. Measured on
# MASS::birthwt with 5 zero weights out of 189 and 40 clusters
# (2026-12-17, sandwich 3.1.3, clubSandwich 0.7.1):
#   * exact: clubSandwich::vcovCR() of an lm or an ivreg, CR0 to CR3 and
#     CR1S (difference 0); the form D M D of .weighted_cluster_vcov() on
#     the rows of positive weight for polr, multinom, betareg, zeroinfl and
#     hurdle (1e-14); glmmTMB (R/vcov_glmmTMB.R); .rms_cluster_sandwich()
#     of a Glm;
#   * wrong: sandwich::vcovHC() of an lm, glm or ivreg (HC0 and HC1 scaled
#     by 184/189, HC2 to HC5 recycled against shorter hat values);
#     sandwich::vcovCL() of the vcovCL classes (184/189, and 7 % for
#     multinom); rms::robcov() of an ols (4.5 %) or an lrm (2.1 %); the
#     scores of a clm, which ordinal recycles against its weights;
#     mlogit (0.1 %);
#   * not formed: clubSandwich on a glm or a glm.nb ("the leading minor
#     of order 1 is not positive");
#   * a gam builds its smooths and chooses their smoothing parameters on
#     every row, those of zero weight included: the fit is not the fit
#     without them (coefficients 2.5 apart on that model), so it has no
#     reference at all.
# survreg, tobit, coxph and cph refuse a zero weight at the fit.

# The registry classes whose cluster-robust variance under zero weights
# equals that of the fit without those rows. Every other class that admits
# a cluster-robust or HC type is refused (.refuse_zero_weights_robust()).
.ZERO_WEIGHT_CR_EXACT <- c(
  "lm",
  "ivreg",
  "polr",
  "multinom",
  "mblogit",
  "betareg",
  "zeroinfl",
  "hurdle",
  "glmmTMB",
  "Glm"
)

# The prior weights of a fit, one per row of the fit (the rows of its model
# frame, those of zero weight included), for the classes that admit an HC
# or a cluster-robust type; NULL for the other classes and for a fit
# without weights. A glm keeps its working weights in `$weights` (an rms
# lrm, which inherits "glm", its prior weights), and polr, clm, mlogit and
# glmmTMB keep the prior weights in their model frame only. A merMod is left to clubSandwich, which refuses any prior weight.
.fit_prior_weights <- function(fit) {
  cls <- .reg_vcov_class(fit)
  if (is.na(cls) || isS4(fit) || !is.list(fit)) {
    return(NULL)
  }
  w <- if (
    cls %in%
      c(
        "lm",
        "ivreg",
        "multinom",
        "betareg",
        "zeroinfl",
        "hurdle",
        "ols",
        "lrm"
      )
  ) {
    fit$weights
  } else if (inherits(fit, "glm")) {
    fit$prior.weights
  } else if (cls %in% c("polr", "clm", "mblogit", "mlogit", "glmmTMB")) {
    mf <- if (inherits(fit, "glmmTMB")) fit$frame else fit$model
    if (is.data.frame(mf)) {
      w <- mf[["(weights)"]]
      # mlogit: one weight per choice situation, the smallest of its rows,
      # as mlogit() reads it. The row of an absent alternative has none.
      if (inherits(fit, "mlogit") && !is.null(w)) {
        chid <- as.character(mlogit::idx(mf)[[1L]])
        w <- tapply(w, factor(chid, unique(chid)), min, na.rm = TRUE)
        w <- as.vector(w)
      }
      w
    }
  }
  if (!is.numeric(w) || length(w) == 0L) NULL else w
}

# The rows of zero prior weight of a fit, as a logical vector over its
# rows, NULL when there are none (or no weights to read).
.zero_weight_rows <- function(fit) {
  w <- .fit_prior_weights(fit)
  if (is.null(w)) {
    return(NULL)
  }
  z <- !is.na(w) & w == 0
  if (any(z)) z else NULL
}

# An HC or cluster-robust type on a fit with zero weights, refused unless
# its matrix equals that of the fit without those rows (see above).
# Called by the public gate before the cluster is looked up, and by
# compute_model_vcov() before any length check.
.refuse_zero_weights_robust <- function(
  fit,
  type,
  call = rlang::caller_env()
) {
  if (!is.character(type) || !grepl("^(HC|CR)", type)) {
    return(invisible(NULL))
  }
  zw <- .zero_weight_rows(fit)
  if (is.null(zw)) {
    return(invisible(NULL))
  }
  if (
    (startsWith(type, "CR") &&
      .reg_vcov_class(fit) %in% .ZERO_WEIGHT_CR_EXACT) ||
      (identical(type, "HC0") &&
        inherits(fit, c("polr", "multinom", "mblogit")))
  ) {
    return(invisible(NULL))
  }
  n0 <- sum(zw)
  why <- if (inherits(fit, "gam")) {
    c(
      "x" = sprintf(
        paste0(
          "%d row(s) have a prior weight of 0. The smooth terms are built ",
          "and their smoothing parameters chosen on every row, those of zero ",
          "weight included, so the fit differs from the fit without them."
        ),
        n0
      ),
      "i" = paste0(
        "Drop the rows of zero weight from the data and refit: the ",
        "robust variance is then available."
      )
    )
  } else {
    c(
      "x" = sprintf(
        paste0(
          "%d row(s) have a prior weight of 0. They stay in the data of the ",
          "fit without being observations, and the %s estimator of this ",
          "class does not leave them out: its matrix would be wrong."
        ),
        n0,
        if (startsWith(type, "HC")) "HC" else "cluster-robust"
      ),
      "i" = paste0(
        "Drop the rows of zero weight from the data and refit: the ",
        "estimates are the same, and the estimator is then computed on ",
        "the observations alone."
      )
    )
  }
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for a `%s` fit with zero weights.",
        type,
        class(fit)[1L]
      ),
      why
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# A cluster vector on the rows of a fit with zero weights, put on the
# convention of the computation: one value per row of the fit. A vector
# with one value per row of positive weight (the rows nobs() counts) is
# expanded. A row of zero weight contributes nothing to any score, but a
# cluster made of such rows alone is not a cluster, while every count of
# clusters (G/(G-1), the t on G - 1 df of CR1S and of `df = "clusters"`,
# the clusters a resampler draws) reads the vector. Such a row whose
# value no row of positive weight carries, or whose value is missing,
# takes the value of the first row of positive weight; the others keep
# theirs, so a random-effect group stays within its cluster. Any other
# vector is returned as it is.
.cluster_on_weighted_rows <- function(cluster, fit) {
  if (is.null(cluster) || !is.atomic(cluster)) {
    return(cluster)
  }
  zw <- .zero_weight_rows(fit)
  if (is.null(zw)) {
    return(cluster)
  }
  keep <- !zw
  if (length(cluster) == sum(keep) && sum(keep) < length(zw)) {
    full <- cluster[rep.int(1L, length(zw))]
    full[keep] <- cluster
    cluster <- full
  }
  if (length(cluster) != length(zw)) {
    return(cluster)
  }
  fill <- cluster[keep & !is.na(cluster)][1L]
  orphan <- zw & (is.na(cluster) | !(cluster %in% cluster[keep]))
  if (length(fill) == 1L && !is.na(fill) && any(orphan)) {
    cluster[orphan] <- fill
  }
  if (is.factor(cluster)) droplevels(cluster) else cluster
}

# The same vector for clubSandwich, on the rows of its design: those of
# positive weight. clubSandwich::vcovCR() takes a vector of that length
# as it is. Any other length goes through its handle_vectors(), which
# reads a vector of the data of the call: it drops the positions of
# na.action(), then the rows of zero weight. A vector that is already on
# the rows of the fit has no such positions. With zero weights and rows
# lost to missing values, the call stopped on missing values the vector
# does not have, and, where the rows of zero weight close the data, it
# went through on shifted clusters, without a message.
.cluster_on_positive_rows <- function(cluster, fit) {
  zw <- .zero_weight_rows(fit)
  if (is.null(zw) || length(cluster) != length(zw)) {
    return(cluster)
  }
  cluster <- cluster[!zw]
  if (is.factor(cluster)) droplevels(cluster) else cluster
}

# `remedy` replaces the closing advice where a remedy is known to work.
.abort_vcov_failed <- function(type, cnd, callee, remedy = NULL) {
  spicy_abort(
    c(
      sprintf("`vcov = \"%s\"` could not be computed for this fit.", type),
      "x" = sprintf(
        "%s failed: %s",
        callee,
        conditionMessage(cnd)
      ),
      "i" = paste0(
        "spicy does not substitute the classical variance here: the ",
        "table would carry classical standard errors under a robust ",
        "label."
      ),
      "i" = remedy %||%
        paste0(
          "Use `vcov = \"classical\"` to ask for the model-based variance ",
          "explicitly, or pick an estimator this fit supports."
        )
    ),
    class = "spicy_unsupported_vcov"
  )
}

# An lme fit whose `subset` and missing values both dropped rows:
# clubSandwich::vcovCR() rebuilds the data of the fit and fails on it
# (clubSandwich 0.7.1, nlme::Orthodont: "all arguments must have the same
# length"), while `subset` alone and missing values alone go through
# (checked by execution, 2026-12-18). The same model fitted on the rows
# already filtered gives the estimator. NULL for any other fit.
.lme_subset_na_remedy <- function(fit) {
  if (
    !inherits(fit, "lme") ||
      is.null(fit$call[["subset"]]) ||
      !length(fit$na.action)
  ) {
    return(NULL)
  }
  paste0(
    "This `lme` fit drops rows by `subset` and for missing values. Refit ",
    "it on the rows it uses, without `subset` (`data = d[keep, ]` with ",
    "the rows of missing values removed): the estimator is then computed."
  )
}

# An estimator token spicy does not have a word for.
#
# The closed vocabulary is asserted at the TOP of compute_model_vcov(),
# before any dispatch, because the HC* and CR* branches select on a
# PREFIX: "HC7", "HC10" and "CRunch" all satisfy startsWith() and used to
# reach sandwich / clubSandwich, which answered in their own words about
# their own `type` argument ("'arg' should be one of ..."). The public
# entry point has always refused an unknown token here (Step 6b of
# validate_vcov_cluster_lists), but the frame layer and the internal
# callers reach this function directly, and a package's vocabulary should
# be enforced by the package (register n. 244(h)).
#
# The hint lists the vocabulary rather than the class's own subset: this
# is the frontier where a token is UNRECOGNIZED, and what a given class
# can compute is the next question, answered by the branches below and by
# .robust_vcov_support() at the public gate.
.abort_unknown_vcov_type <- function(type) {
  shown <- if (is.character(type) && length(type) == 1L && !is.na(type)) {
    type
  } else {
    # format(NULL) is "NULL", but format(character(0)) is character(0),
    # which pasted to "" and printed the empty sentence
    # `Unknown \`vcov\` type "".` -- a message naming no token at all.
    # An absent token is described rather than quoted.
    parts <- format(type)
    if (length(parts) == 0L) "<none>" else paste(parts, collapse = ", ")
  }
  spicy_abort(
    c(
      sprintf("Unknown `vcov` type \"%s\".", shown),
      "i" = sprintf(
        "Valid types: %s.",
        paste(.quote_val(.VCOV_COMPUTE_MODES), collapse = ", ")
      )
    ),
    class = "spicy_invalid_input"
  )
}

compute_model_vcov <- function(
  fit,
  type = "classical",
  cluster = NULL,
  weights = NULL,
  boot_n = 1000L
) {
  # The spicy vocabulary, before any engine's. See
  # .abort_unknown_vcov_type().
  if (!isTRUE(type %in% .VCOV_COMPUTE_MODES)) {
    .abort_unknown_vcov_type(type)
  }
  # quantreg::rq routes to its own summary-based backends BEFORE the
  # generic branches: "classical" must resolve to the nid sandwich (not
  # stats::vcov(), which has no rq method), and "bootstrap" must reach
  # quantreg's native boot.rq (the generic lm/glm-refit resampler guard
  # below would refuse it).
  if (inherits(fit, "rq")) {
    return(.rq_vcov(fit, type = type, cluster = cluster, boot_n = boot_n)$cov)
  }
  # A panel model: its own cluster-robust variances, aligned with the
  # rows plm used (R/regression_frame_plm.R). sandwich::vcovHC() would
  # hand any HC type to plm's Arellano variance clustered by individual,
  # under an HC label.
  if (inherits(fit, "plm")) {
    if (identical(type, "classical")) {
      return(stats::vcov(fit))
    }
    return(.plm_robust_vcov(fit, type, cluster)$V)
  }
  # A vglm fit: spicy's own scores and observed information
  # (R/regression_frame_vgam.R).
  if (inherits(fit, "spicy_vglm") && !identical(type, "classical")) {
    return(.vglm_robust_vcov(fit, type, cluster))
  }
  # Survey-design guard: for a design fit the DESIGN is the variance
  # authority, so every estimator that re-derives a variance from the
  # working model is refused here -- BEFORE the branches below, which all
  # return a silently wrong matrix for these classes:
  #   * HC0-HC4 reach sandwich::vcovHC.glm, whose meat is built from the
  #     working residuals of the quasi-likelihood fit and whose bread is
  #     scaled by the SUM OF THE SAMPLING WEIGHTS instead of n. Measured on
  #     svyglm(api00 ~ ell, dclus1): SE 51864 (HC3) against 26.90
  #     design-correct -- a factor of ~1900, upward.
  #   * bootstrap / jackknife pass the inherits(fit, c("lm", "glm")) test
  #     below and resample ROWS, which destroys the cluster structure the
  #     design declares. Same fit: SE 10.9 against 26.90 -- a factor of
  #     ~0.4, downward, i.e. anti-conservative.
  #   * CR* would dispatch to clubSandwich's glm method (no vcovCR.svyglm
  #     exists), ignoring strata, FPC and calibration.
  # The public entry point already refuses these in
  # validate_vcov_cluster_lists() (.robust_vcov_support() grants a design
  # fit "classical" only); this guard closes the direct / internal route
  # -- as_regression_frame(fit, vcov = ) and .apply_robust_vcov_to_coefs()
  # -- which bypasses that gate. "model" and "survey-Taylor" are the
  # frame-level aliases of the design-based default never reach here
  # (.apply_robust_vcov_to_coefs() short-circuits them). The guard covers
  # EVERY known estimator, HC4m included: the unknown ones no longer
  # arrive, the vocabulary gate at the top of the function having already
  # answered them.
  if (
    .is_design_fit(fit) &&
      type %in% setdiff(.VCOV_COMPUTE_MODES, "classical")
  ) {
    spicy_abort(
      c(
        sprintf(
          "`vcov = \"%s\"` is not available for a survey-design fit (`%s`).",
          type,
          class(fit)[1L]
        ),
        "i" = paste0(
          "The survey design is the variance authority: strata, clusters, ",
          "finite population correction and calibration are already carried ",
          "by the fit's own variance (Taylor linearization or replicate ",
          "weights), which is what the default reports."
        ),
        "i" = paste0(
          "To change the variance estimator, change the DESIGN -- ",
          "survey::svydesign(ids = , strata = , fpc = ) or ",
          "survey::as.svrepdesign() -- and refit."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  # D2(a) guard: the resamplers refit the model with stats::lm() / stats::glm(),
  # so for any other class they would silently fit a WRONG model on the
  # resamples (an lm on survival times, etc.). The orchestrator's per-class
  # capability check (validate_vcov_cluster_lists) already rejects this, but
  # guard here too so a direct/internal caller cannot trigger the silent misfit.
  # rms ols/lrm/Glm layer "lm"/"glm" into their class vector but use "="-style
  # coef names the stats::lm/glm refit cannot reproduce (a noisy classical
  # fallback), so exclude them explicitly -- matching the clean abort cph gets.
  if (
    type %in%
      c("bootstrap", "jackknife") &&
      (!inherits(fit, c("lm", "glm")) ||
        inherits(fit, c("ols", "lrm", "cph", "Glm")))
  ) {
    spicy_abort(
      sprintf(
        "`vcov = \"%s\"` (resampling) is only available for lm / glm fits, not `%s`.",
        type,
        class(fit)[1L]
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  if (identical(type, "classical")) {
    return(.fit_vcov(fit))
  }

  # glmmTMB: its own cluster sandwich (R/vcov_glmmTMB.R), which also
  # answers the tokens it refuses -- HC* included, which sandwich::vcovHC()
  # would otherwise hand to glmmTMB as a sandwich clustered on the finest
  # grouping factor, under an HC label.
  if (inherits(fit, "glmmTMB")) {
    return(.glmmTMB_cluster_robust_vcov(fit, type = type, cluster = cluster))
  }

  # A negative-binomial pscl fit: vcovCL() would return a sandwich without
  # the score of theta (.pscl_is_negbin()). The public gate refuses it
  # first; this closes the internal route.
  if (.pscl_is_negbin(fit) && grepl("^(HC|CR)", type)) {
    .pscl_negbin_refuse_vcov(fit, type)
  }

  if (identical(type, "bootstrap")) {
    return(compute_resample_vcov_bootstrap(
      fit,
      cluster = cluster,
      weights = weights,
      boot_n = boot_n
    ))
  }

  if (identical(type, "jackknife")) {
    return(compute_resample_vcov_jackknife(
      fit,
      cluster = cluster,
      weights = weights
    ))
  }

  if (identical(type, .KR_VCOV)) {
    return(.kr_vcov(fit))
  }

  if (inherits(fit, "ivreg") && !is.null(fit$offset)) {
    # A fit without its model frame fails below, with its message.
    fit <- tryCatch(.ivreg_offset_residuals(fit), error = function(e) fit)
  }

  if (startsWith(type, "HC")) {
    .refuse_zero_weights_robust(fit, type)
    if (inherits(fit, .SCORE_HC0_CLASSES)) {
      if (!identical(type, "HC0")) {
        .cluster_refuse_vcov(fit, type)
      }
      .refuse_cr_multinom_counts(fit, type)
      # The scores, one per row, and D M D: no matrix of sandwich, whose
      # bread counts a weighted polr by the sum of its weights.
      return(tryCatch(
        .dmd_vcov(fit, .score_rows(fit)),
        error = function(e) {
          .abort_vcov_failed(type, e, "The computation of the scores")
        }
      ))
    }
    # mgcv fits: spicy supplies the score, the bread and the hat values
    # (R/vcov_mgcv.R); sandwich's own route is wrong for them.
    hc_fit <- if (inherits(fit, "gam")) .mgcv_sandwich_wrap(fit) else fit
    hc_engine <- sandwich::vcovHC
    if (inherits(fit, "ivreg")) {
      class(hc_fit) <- c("spicy_ivreg", class(fit))
      hc_engine <- sandwich::vcovHC.default
    }
    # sandwich's warnings are held: a variance that is not finite is
    # refused with its cause (.abort_hc_not_finite()), and its warning
    # would only repeat it. They are given as they are otherwise.
    held <- list()
    vc <- withCallingHandlers(
      tryCatch(
        hc_engine(hc_fit, type = type),
        error = function(e) .abort_vcov_failed(type, e, "sandwich::vcovHC()")
      ),
      warning = function(w) {
        held[[length(held) + 1L]] <<- w
        invokeRestart("muffleWarning")
      }
    )
    if (!all(is.finite(diag(as.matrix(vc))))) {
      .abort_hc_not_finite(fit, type)
    }
    # HC0 and HC1 count the squared residuals, and the residual of an
    # observation of leverage 1 is 0 whatever the data.
    one <- if (length(held)) .leverage_one(fit)
    if (length(one) > 0L) {
      .warn_leverage_one_small(one, type)
    }
    if (length(one) > 0L || inherits(fit, "ivreg")) {
      held <- list()
    }
    for (w in held) {
      warning(w) # nocov (sandwich warns here for a leverage of 1 only)
    }
    return(vc)
  }

  if (startsWith(type, "CR")) {
    if (is.null(cluster)) {
      spicy_abort(
        sprintf(
          "`vcov = \"%s\"` requires `cluster` to be specified.",
          type
        ),
        class = "spicy_invalid_input"
      )
    }
    # Defense-in-depth: validate the cluster length here too (the public
    # validator already checks it, but a direct/internal caller bypasses that),
    # BEFORE sandwich/clubSandwich so a wrong length never surfaces their
    # locale-dependent internal error. Shared single source of truth.
    # Zero weights first: a refusal gives its reason, never a length.
    .refuse_zero_weights_robust(fit, type)
    cluster <- .cluster_on_weighted_rows(cluster, fit)
    .check_cluster_length(fit, cluster)
    .check_cluster_no_na(fit, cluster)
    # Cluster-robust backend by class. The CR0..CR3 bias-reduction variants are
    # a clubSandwich concept; the other backends compute the plain cluster
    # sandwich, requested by the token that names it, the others refused
    # (.cluster_tokens()):
    #   * coxph / cph -> Lin & Wei (1989) grouped-dfbeta = coxph(cluster=); the
    #     field-standard Cox robust SE (clubSandwich gives a different,
    #     non-standard result for Cox). No small-sample factor: CR0.
    #   * ols / lrm / cph / Glm (rms) -> rms::robcov() native cluster sandwich
    #     (Huber-White; Lin-Wei for cph). Requires the fit's x = TRUE, y = TRUE.
    #     No small-sample factor: CR0.
    #   * the .VCOVCL_CLASSES -> sandwich::vcovCL, or the same sandwich by
    #     .weighted_cluster_vcov() (clubSandwich has no usable method for
    #     these classes): CR0 and CR1. gam / bam reach vcovCL() through the
    #     wrapper of R/vcov_mgcv.R, which supplies the score and mgcv's
    #     penalized bread. Negative-binomial pscl fits are refused above.
    #   * lm / glm / lmer / lme -> clubSandwich bias-reduced CR*.
    tokens <- .cluster_tokens(fit)
    if (!is.null(tokens) && !type %in% tokens) {
      .cluster_refuse_vcov(fit, type)
    }
    # rms first: cph inherits "coxph", but robcov() == the Lin-Wei sandwich and
    # gives a clearer x/y error, so route the whole rms family through it.
    if (inherits(fit, c("ols", "lrm", "cph", "Glm"))) {
      return(.rms_robust_vcov(fit, cluster))
    }
    if (inherits(fit, "coxph")) {
      return(.coxph_cluster_robust_vcov(fit, cluster))
    }
    if (inherits(fit, .VCOVCL_CLASSES)) {
      cl_fit <- if (inherits(fit, "gam")) .mgcv_sandwich_wrap(fit) else fit
      # vcovCL() takes G, of its G/(G-1), from the levels of a factor:
      # unused levels would count as clusters.
      if (is.factor(cluster)) {
        cluster <- droplevels(cluster)
      }
      # One cluster: vcovCL() fails with "non-conformable arrays".
      if (length(unique(cluster)) < 2L) {
        .abort_single_cluster(type)
      }
      .refuse_cr_multinom_counts(fit, type)
      # Most of these classes: the form D M D (.weighted_cluster_vcov()).
      vc_w <- tryCatch(
        .weighted_cluster_vcov(fit, cluster, type),
        error = function(e) {
          .abort_vcov_failed(type, e, "The computation of the scores")
        }
      )
      if (!is.null(vc_w)) {
        return(vc_w)
      }
      return(tryCatch(
        sandwich::vcovCL(
          cl_fit,
          cluster = cluster,
          type = "HC0",
          cadjust = identical(type, "CR1")
        ),
        error = function(e) .abort_vcov_failed(type, e, "sandwich::vcovCL()")
      ))
    }
    # (svyglm has no vcovCR method either -- the call would land on
    # vcovCR.glm and ignore the design -- but it never reaches this
    # branch: the survey-design guard at the top of compute_model_vcov()
    # refuses CR* along with every other model-derived estimator, and
    # names the design as the authority.)
    .spicy_require(
      "clubSandwich",
      sprintf("`vcov = \"%s\"`", type),
      class = "spicy_invalid_input"
    )
    .refuse_cr_nlme_no_data(fit, type)
    .refuse_cr_nlme_contrasts(fit, type)
    return(tryCatch(
      clubSandwich::vcovCR(
        .lmer_offset_in_response(fit),
        type = type,
        cluster = .cluster_on_positive_rows(cluster, fit)
      ),
      error = function(e) {
        .abort_vcov_failed(
          type,
          e,
          "clubSandwich::vcovCR()",
          .lme_subset_na_remedy(fit)
        )
      }
    ))
  }

  # Reached only by a token the vocabulary DOES contain and no branch
  # above claims: the quantreg family ("nid" / "iid" / "ker" / "rank") on
  # a fit that is not an rq. The public gate refuses that combination by
  # class before it gets here; this is the internal route's answer.
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for `%s` models.",
        type,
        class(fit)[1L]
      ),
      "i" = paste0(
        "\"nid\", \"iid\", \"ker\" and \"rank\" are quantile-regression ",
        "estimators (`quantreg::rq`)."
      )
    ),
    class = "spicy_unsupported_vcov"
  )
}

# The residuals of an ivreg fit with an offset. AER's ivreg() takes them as
# y - X b and leaves the offset out (AER 1.2-17, 2026-12-27), ivreg's as
# y - X b - offset: the second, whichever package fitted.
.ivreg_offset_residuals <- function(fit) {
  X <- stats::model.matrix(fit, component = "regressors")
  b <- fit$coefficients
  ok <- !is.na(b)
  y <- fit$fitted.values + fit$residuals
  fit$residuals <- y - drop(X[, ok, drop = FALSE] %*% b[ok]) - fit$offset
  fit
}

# An lmer fit with an offset, for clubSandwich, whose residuals are
# y - X b (0.7.1, 2026-12-27): the offset is taken off the response, which
# leaves the estimates and the model variance as they are. `resp` is a
# reference object, copied so that the user's fit is not changed.
.lmer_offset_in_response <- function(fit) {
  off <- if (inherits(fit, "lmerMod")) .fit_cond_offset(fit)
  if (!is.null(off)) {
    resp <- fit@resp$copy()
    resp$y <- resp$y - off
    fit@resp <- resp
  }
  fit
}

# Internal: nonparametric / cluster bootstrap variance-covariance
# matrix of the coefficient vector. Resamples observations (or whole
# clusters when `cluster` is supplied), refits `lm()` on each
# replicate, and returns the empirical covariance of the bootstrapped
# coefficients. References: Davison & Hinkley (1997); Cameron, Gelbach
# & Miller (2008) for the cluster bootstrap.
compute_resample_vcov_bootstrap <- function(
  fit,
  cluster = NULL,
  weights = NULL,
  boot_n = 1000L
) {
  # The covariance is refused below 10 valid replicates (after the loop),
  # so a `boot_n` under 10 can never give one: refused before any refit,
  # with that reason rather than as a failure of the resamples. The
  # validator of `boot_n` (`validate_boot_n()`) accepts any count, the
  # floor being the variance's, whichever function asks for it.
  if (boot_n < 10L) {
    spicy_abort(
      c(
        sprintf(
          "A bootstrap variance needs at least 10 replicates: `boot_n = %d`.",
          as.integer(boot_n)
        ),
        "i" = "Increase `boot_n`, or use an analytic `vcov` (\"HC3\", \"CR2\", ...)."
      ),
      class = "spicy_invalid_input"
    )
  }
  # Each replicate refits on resampled rows of the FIXED evaluated design
  # (model.matrix / model.response), not by re-evaluating the formula on
  # a resampled model frame. Formula re-evaluation cannot see wrapped
  # columns (`factor(cyl)`, `log(x)`, `poly(x, 2)`): it either failed on
  # every replicate (silently degrading to the classical fallback below)
  # or -- worse -- re-evaluated the transform against the caller's
  # environment, pairing resampled rows with UNRESAMPLED columns and
  # returning a silently wrong covariance. Row-wise transforms give
  # identical replicate coefficients either way; basis terms (`poly()`,
  # `splines::ns()`) keep the original basis, so replicate coefficients
  # stay comparable across resamples.
  mm <- stats::model.matrix(fit)
  mf <- stats::model.frame(fit)
  resp <- stats::model.response(mf)
  off <- stats::model.offset(mf)
  n_obs <- nrow(mm)
  orig_coefs <- stats::coef(fit)
  k <- length(orig_coefs)
  coef_names <- names(orig_coefs)

  if (is.null(weights)) {
    weights <- stats::weights(fit)
  }

  # Class-aware refit: glm fits must be re-fit with stats::glm.fit and
  # the original family / link, otherwise the bootstrap variance is
  # computed for a misspecified linear model on the (often binary)
  # response. The original family is captured once and reused.
  is_glm <- inherits(fit, "glm")
  fam <- if (is_glm) stats::family(fit) else NULL
  glm_ctrl <- if (is_glm) fit$control %||% stats::glm.control() else NULL
  if (is_glm) {
    # A two-column cbind(successes, failures) binomial response must not
    # reach glm.fit() as a matrix: `weights` here are POST-initialize
    # (user weights times the row totals), and the binomial `initialize`
    # would multiply the totals in again on EVERY replicate, so each
    # refit ran on effective weights = totals^2 (SE errors growing with
    # the spread of the totals -- past 30% on real data). Convert once
    # to the stored-y representation (`.glm_stored_response()`,
    # R/glm_compute.R) before any resampling: `resp` becomes the
    # proportion vector and no valid glm response is a matrix past this
    # point (non-binomial families reject matrices at fit time).
    cv <- .glm_stored_response(resp, fam, weights)
    resp <- cv$y
    weights <- cv$wt
  }
  pos <- .resample_rows(mm, resp, off, weights, cluster)
  mm <- pos$mm
  resp <- pos$resp
  off <- pos$off
  weights <- pos$weights
  cluster <- pos$cluster
  n_obs <- nrow(mm)
  refit_coefs <- function(boot_idx) {
    x_b <- mm[boot_idx, , drop = FALSE]
    w_b <- if (is.null(weights)) {
      rep.int(1, length(boot_idx))
    } else {
      weights[boot_idx]
    }
    off_b <- if (is.null(off)) NULL else off[boot_idx]
    z <- if (is_glm) {
      tryCatch(
        suppressWarnings(stats::glm.fit(
          x = x_b,
          y = resp[boot_idx],
          weights = w_b,
          offset = off_b,
          family = fam,
          control = glm_ctrl
        )),
        error = function(e) NULL
      )
    } else {
      tryCatch(
        suppressWarnings(stats::lm.wfit(
          x = x_b,
          y = resp[boot_idx],
          w = w_b,
          offset = off_b
        )),
        error = function(e) NULL
      )
    }
    if (is.null(z)) NULL else z$coefficients
  }

  beta_boot <- matrix(NA_real_, nrow = boot_n, ncol = k)
  colnames(beta_boot) <- coef_names

  if (is.null(cluster)) {
    # Nonparametric obs bootstrap
    for (b in seq_len(boot_n)) {
      boot_idx <- sample.int(n_obs, n_obs, replace = TRUE)
      coefs_b <- refit_coefs(boot_idx)
      if (!is.null(coefs_b)) {
        common <- intersect(names(coefs_b), coef_names)
        beta_boot[b, common] <- coefs_b[common]
      }
    }
  } else {
    # Cluster bootstrap: resample whole clusters
    unique_g <- unique(cluster)
    G <- length(unique_g)
    cl_indices <- split(seq_along(cluster), cluster)
    for (b in seq_len(boot_n)) {
      boot_g <- sample(unique_g, G, replace = TRUE)
      boot_idx <- unlist(cl_indices[as.character(boot_g)], use.names = FALSE)
      coefs_b <- refit_coefs(boot_idx)
      if (!is.null(coefs_b)) {
        common <- intersect(names(coefs_b), coef_names)
        beta_boot[b, common] <- coefs_b[common]
      }
    }
  }

  valid <- stats::complete.cases(beta_boot)
  n_valid <- sum(valid)
  if (n_valid < 10L) {
    # Pre-1.0 hard error (was: classical fallback under a "bootstrap"
    # footer -- the footer lied about the estimator actually applied).
    spicy_abort(
      c(
        sprintf(
          "Bootstrap failed: only %d of %d replicates produced a full coefficient vector.",
          n_valid,
          boot_n
        ),
        "i" = paste0(
          "The resampled refits are unstable (rank-deficient or ",
          "non-converged resamples). Increase `boot_n`, simplify the ",
          "model, or use an analytic `vcov` (\"HC3\", \"CR2\", ...)."
        )
      ),
      class = "spicy_resampling_failed"
    )
  }
  if (n_valid < boot_n %/% 2L) {
    spicy_warn(
      c(
        sprintf(
          "Bootstrap: %d / %d replicates failed (likely rank-deficient resamples).",
          boot_n - n_valid,
          boot_n
        ),
        "i" = sprintf(
          "The bootstrap vcov is computed from the %d valid replicates.",
          n_valid
        )
      ),
      class = "spicy_fallback"
    )
  }

  beta_boot <- beta_boot[valid, , drop = FALSE]
  vc <- stats::cov(beta_boot)
  # Percentile CIs (`ci_method = "boot_percentile"`) reuse THESE replicates
  # -- never a second resampling pass -- and the footer reports the VALID
  # replicate count (Stata's bootstrap header reports completed
  # replications, not requested ones).
  attr(vc, "beta_boot") <- beta_boot
  attr(vc, "boot_n_valid") <- n_valid
  vc
}

# The rows a resampler draws from or leaves out: those of positive
# weight. A row of zero weight is not an observation: the jackknife made
# one replicate per row of the model frame, those rows included (SE(lwt)
# 1.7464682 on MASS::birthwt with 8 zero weights, against 1.7462629 for
# the fit without them and for the leave-one-out by hand on its 181
# rows), and the bootstrap drew among them. On these rows, with the same
# seed, both draw what they draw for the fit without those rows. A
# cluster of the length of the rows is cut the same way, so the clusters
# drawn are those with an observation.
.resample_rows <- function(mm, resp, off, weights, cluster) {
  keep <- if (length(weights) == nrow(mm)) {
    which(!is.na(weights) & weights > 0)
  }
  if (is.null(keep) || length(keep) == nrow(mm)) {
    return(list(
      mm = mm,
      resp = resp,
      off = off,
      weights = weights,
      cluster = cluster
    ))
  }
  if (!is.null(cluster) && length(cluster) == nrow(mm)) {
    cluster <- cluster[keep]
  }
  list(
    mm = mm[keep, , drop = FALSE],
    resp = resp[keep],
    off = if (is.null(off)) NULL else off[keep],
    weights = weights[keep],
    cluster = cluster
  )
}

# Internal: leave-one-out (or leave-one-cluster-out) jackknife
# variance-covariance matrix of the coefficient vector. References:
# Quenouille (1956) and Tukey (1958) for the original jackknife;
# MacKinnon & White (1985) for the linear-regression form.
compute_resample_vcov_jackknife <- function(
  fit,
  cluster = NULL,
  weights = NULL
) {
  # Leave-one-out refits run on the FIXED evaluated design, exactly like
  # the bootstrap resampler above (see the rationale there): formula
  # re-evaluation on a subset model frame cannot see wrapped columns and
  # either failed every replicate or silently leaked the caller's
  # environment.
  mm <- stats::model.matrix(fit)
  mf <- stats::model.frame(fit)
  resp <- stats::model.response(mf)
  off <- stats::model.offset(mf)
  n_obs <- nrow(mm)
  orig_coefs <- stats::coef(fit)
  k <- length(orig_coefs)
  coef_names <- names(orig_coefs)

  if (is.null(weights)) {
    weights <- stats::weights(fit)
  }

  # Class-aware refit: glm fits must be re-fit with stats::glm.fit and
  # the original family / link (see `compute_resample_vcov_bootstrap`
  # for the same rationale).
  is_glm <- inherits(fit, "glm")
  fam <- if (is_glm) stats::family(fit) else NULL
  glm_ctrl <- if (is_glm) fit$control %||% stats::glm.control() else NULL
  if (is_glm) {
    # cbind() binomial response -> stored-y representation before any
    # leave-out refit (see `compute_resample_vcov_bootstrap` above for
    # the totals^2 mechanism this prevents).
    cv <- .glm_stored_response(resp, fam, weights)
    resp <- cv$y
    weights <- cv$wt
  }
  pos <- .resample_rows(mm, resp, off, weights, cluster)
  mm <- pos$mm
  resp <- pos$resp
  off <- pos$off
  weights <- pos$weights
  cluster <- pos$cluster
  n_obs <- nrow(mm)
  refit_coefs <- function(jack_idx) {
    x_g <- mm[jack_idx, , drop = FALSE]
    w_g <- if (is.null(weights)) {
      rep.int(1, length(jack_idx))
    } else {
      weights[jack_idx]
    }
    off_g <- if (is.null(off)) NULL else off[jack_idx]
    z <- if (is_glm) {
      tryCatch(
        suppressWarnings(stats::glm.fit(
          x = x_g,
          y = resp[jack_idx],
          weights = w_g,
          offset = off_g,
          family = fam,
          control = glm_ctrl
        )),
        error = function(e) NULL
      )
    } else {
      tryCatch(
        suppressWarnings(stats::lm.wfit(
          x = x_g,
          y = resp[jack_idx],
          w = w_g,
          offset = off_g
        )),
        error = function(e) NULL
      )
    }
    if (is.null(z)) NULL else z$coefficients
  }

  if (is.null(cluster)) {
    G <- n_obs
    units <- seq_len(n_obs)
    leave_out <- function(g) which(units != g)
  } else {
    unique_g <- unique(cluster)
    G <- length(unique_g)
    leave_out <- function(g) which(cluster != unique_g[g])
  }

  beta_jack <- matrix(NA_real_, nrow = G, ncol = k)
  colnames(beta_jack) <- coef_names
  for (g in seq_len(G)) {
    coefs_g <- refit_coefs(leave_out(g))
    if (!is.null(coefs_g)) {
      common <- intersect(names(coefs_g), coef_names)
      beta_jack[g, common] <- coefs_g[common]
    }
  }

  valid <- stats::complete.cases(beta_jack)
  n_valid <- sum(valid)
  if (n_valid < 2L) {
    # Pre-1.0 hard error (was: classical fallback under a "jackknife"
    # footer -- the footer lied about the estimator actually applied).
    spicy_abort(
      c(
        "Jackknife failed: fewer than 2 valid leave-out replicates.",
        "i" = paste0(
          "The leave-out refits are unstable (rank-deficient or ",
          "non-converged subsets). Simplify the model or use an ",
          "analytic `vcov` (\"HC3\", \"CR2\", ...)."
        )
      ),
      class = "spicy_resampling_failed"
    )
  }
  beta_jack <- beta_jack[valid, , drop = FALSE]
  beta_mean <- colMeans(beta_jack)
  centered <- sweep(beta_jack, 2L, beta_mean, FUN = "-")
  scale <- (n_valid - 1L) / n_valid
  scale * crossprod(centered)
}

# Equal-tailed percentile interval from bootstrap replicates, following the
# boot::boot.ci(type = "perc") convention exactly: the (R+1)*alpha-th order
# statistics, interpolated between adjacent order statistics on the normal
# quantile scale when (R+1)*alpha is not an integer (boot:::norm.inter;
# Davison & Hinkley 1997, ch. 5). Implemented locally -- no new dependency --
# and cross-validated against boot::boot.ci in the test suite.
.boot_percentile_ci <- function(t, ci_level) {
  t <- t[is.finite(t)]
  R <- length(t)
  alpha <- c((1 - ci_level) / 2, (1 + ci_level) / 2)
  rk <- (R + 1) * alpha
  k <- trunc(rk)
  tstar <- sort(t)
  out <- numeric(2L)
  for (j in 1:2) {
    if (k[j] == 0L) {
      out[j] <- tstar[1L] # extreme order statistic (small R)
    } else if (k[j] >= R) {
      out[j] <- tstar[R] # extreme order statistic (small R)
    } else if (k[j] == rk[j]) {
      out[j] <- tstar[k[j]] # integer rank: exact order statistic
    } else {
      # Interpolate between order statistics k and k + 1 on the normal
      # quantile scale (norm.inter).
      q_a <- stats::qnorm(alpha[j])
      q_k <- stats::qnorm(k[j] / (R + 1))
      q_k1 <- stats::qnorm((k[j] + 1L) / (R + 1))
      out[j] <- tstar[k[j]] +
        (q_a - q_k) / (q_k1 - q_k) * (tstar[k[j] + 1L] - tstar[k[j]])
    }
  }
  out
}

# Internal: single-coefficient inference (estimate, SE, statistic, df, p, CI).
# Class-generic. The reference distribution of the classical / HC* default path
# is chosen by `test`, NOT by the fit class: `test = "t"` uses df.residual(fit)
# (or `df_resid` when supplied) -- the OLS / lmer convention; `test = "z"` uses
# df = Inf -- the ML convention (cox, ordinal, glmmTMB, and a glm whose
# dispersion is fixed; a glm takes the test its summary() reports). Resampling
# (bootstrap / jackknife) is always asymptotic z; CR* is always clubSandwich
# Satterthwaite t (falling back to z when coef_test fails).
compute_coef_inference <- function(
  fit,
  coef_idx,
  vc,
  vcov_type,
  cluster = NULL,
  ci_level = 0.95,
  test = c("t", "z"),
  df_resid = NULL,
  estimates = NULL,
  ci_method = "wald",
  cr_test = NULL
) {
  test <- match.arg(test)
  # Point estimates are stats::coef(fit) for most classes. Classes whose
  # coef() is NOT the fixed-effect vector (e.g. merMod, where coef() returns
  # the per-group random-effect-adjusted coefficients) pass `estimates`
  # explicitly (lme4::fixef(fit)). The clubSandwich coef_test() path already
  # operates on the fixed effects, so only the estimate source needs overriding.
  cf <- if (!is.null(estimates)) estimates else stats::coef(fit)
  estimate <- unname(cf[coef_idx])

  # Rank-deficient guard: when lm()/glm() drops a perfectly collinear column it
  # keeps an NA entry in stats::coef(fit), but sandwich::vcovHC() /
  # clubSandwich::vcovCR() / coef_test() DROP that column, so the robust matrix
  # is NARROWER than the full coef vector. Indexing those by the full-vector
  # position `coef_idx` would shift every coef after a dropped one onto the
  # WRONG variance (and push the last out of range -> NA). Index by coefficient
  # NAME instead, falling back to position only when names are unavailable.
  # stats::vcov(fit) keeps the NA row/col, so the classical path is unaffected
  # either way. Dropped coefs never reach here -- build_b_rows() short-circuits
  # them to NA rows -- so a present name always resolves in the robust matrix.
  coef_name <- if (!is.null(names(cf))) names(cf)[coef_idx] else NA_character_
  .robust_pos <- function(nms) {
    if (!is.na(coef_name) && !is.null(nms) && coef_name %in% nms) {
      match(coef_name, nms)
    } else {
      coef_idx
    }
  }
  .se_at <- function(mat) {
    # diag() drops names, so take the coefficient names from the matrix
    # dimnames (sandwich / vcov keep them) for the name-based lookup.
    nms <- rownames(mat) %||% colnames(mat)
    dv <- diag(mat)
    pos <- .robust_pos(nms)
    if (is.na(pos) || pos > length(dv)) NA_real_ else sqrt(dv[[pos]])
  }

  # Resampling-based vcov: asymptotic z inference (df = Inf).
  if (vcov_type %in% c("bootstrap", "jackknife")) {
    se_est <- .se_at(vc)
    stat <- estimate / se_est
    crit <- stats::qnorm(1 - (1 - ci_level) / 2)
    pval <- 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
    ci_lo <- estimate - crit * unname(se_est)
    ci_hi <- estimate + crit * unname(se_est)
    # `ci_method = "boot_percentile"` (bootstrap only, validated upstream):
    # replace ONLY the CI bounds with equal-tailed percentile intervals of
    # the stored replicates -- estimate, SE, statistic and p stay Wald from
    # the bootstrap covariance (the Stata convention: normal-based table
    # CIs by default, percentile via estat bootstrap on request).
    if (identical(ci_method, "boot_percentile")) {
      bb <- attr(vc, "beta_boot")
      if (!is.null(bb) && !is.na(coef_name) && coef_name %in% colnames(bb)) {
        pci <- .boot_percentile_ci(bb[, coef_name], ci_level)
        ci_lo <- pci[1L]
        ci_hi <- pci[2L]
      }
    }
    return(list(
      estimate = estimate,
      se = unname(se_est),
      statistic = unname(stat),
      df = Inf,
      p.value = unname(pval),
      ci_lower = ci_lo,
      ci_upper = ci_hi,
      test_type = "z"
    ))
  }

  # "CR1S" (lm only): the full Stata `regress, vce(cluster)` convention --
  # CR1S small-sample scaling (equal to sandwich::vcovCL(type = "HC1"),
  # pinned by tests) with t(G - 1) inference, G = number of clusters.
  # Satterthwaite df here would silently break the Stata correspondence
  # that is this token's whole purpose, so the branch runs BEFORE the
  # generic CR* Satterthwaite path below.
  if (identical(vcov_type, "CR1S") && !is.null(cluster)) {
    se_est <- .se_at(vc)
    df <- length(unique(cluster[!is.na(cluster)])) - 1
    stat <- estimate / se_est
    crit <- stats::qt(1 - (1 - ci_level) / 2, df = df)
    pval <- 2 * stats::pt(abs(stat), df = df, lower.tail = FALSE)
    return(list(
      estimate = estimate,
      se = unname(se_est),
      statistic = unname(stat),
      df = as.double(df),
      p.value = unname(pval),
      ci_lower = estimate - crit * unname(se_est),
      ci_upper = estimate + crit * unname(se_est),
      test_type = "t"
    ))
  }

  if (startsWith(vcov_type, "CR") && !is.null(cluster)) {
    ct <- cr_test %||% .cr_coef_test(fit, vc, vcov_type, cluster)
    # Index the coef_test() rows by NAME (rank-deficient guard, see above):
    # coef_test() drops collinear columns, so a present coefficient may sit at a
    # different row than its full-vector position coef_idx.
    cr_pos <- if (!is.null(ct) && is.data.frame(ct)) {
      .robust_pos(rownames(ct))
    } else {
      NA_integer_
    }
    if (
      !is.null(ct) &&
        is.data.frame(ct) &&
        !is.na(cr_pos) &&
        cr_pos <= nrow(ct) &&
        all(c("df_Satt", "p_Satt", "SE", "tstat") %in% names(ct))
    ) {
      df <- ct$df_Satt[cr_pos]
      se_est <- ct$SE[cr_pos]
      stat <- ct$tstat[cr_pos]
      pval <- ct$p_Satt[cr_pos]
      test_type <- "t"
      if (is.finite(df) && df > 0) {
        crit <- stats::qt(1 - (1 - ci_level) / 2, df = df)
      } else {
        # Satterthwaite df that are not finite: the interval, the p-value
        # and the label all take the normal distribution.
        df <- Inf
        crit <- stats::qnorm(1 - (1 - ci_level) / 2)
        pval <- 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
        test_type <- "z"
      }
      return(list(
        estimate = estimate,
        se = unname(se_est),
        statistic = unname(stat),
        df = as.double(unname(df)),
        p.value = unname(pval),
        ci_lower = estimate - crit * unname(se_est),
        ci_upper = estimate + crit * unname(se_est),
        test_type = test_type
      ))
    }
  }

  # Classical / HC* / CR-fallback default path: t (df.residual or `df_resid`)
  # for `test = "t"`, z (df = Inf) for `test = "z"`. The axis is the estimator's
  # reference distribution, not the fit class.
  se_est <- .se_at(vc)
  stat <- estimate / se_est
  if (identical(test, "z")) {
    df <- Inf
    crit <- stats::qnorm(1 - (1 - ci_level) / 2)
    pval <- 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
    test_type <- "z"
  } else {
    # A class without df.residual() (lme, reached here when `df` skips
    # the CR test) falls back to z, which `df` then replaces.
    df <- df_resid %||% stats::df.residual(fit) %||% Inf
    if (is.finite(df) && df > 0) {
      crit <- stats::qt(1 - (1 - ci_level) / 2, df = df)
      pval <- 2 * stats::pt(abs(stat), df = df, lower.tail = FALSE)
      test_type <- "t"
    } else {
      crit <- stats::qnorm(1 - (1 - ci_level) / 2)
      pval <- 2 * stats::pnorm(abs(stat), lower.tail = FALSE)
      test_type <- "z"
    }
  }
  list(
    estimate = estimate,
    se = unname(se_est),
    statistic = unname(stat),
    df = as.double(df),
    p.value = unname(pval),
    ci_lower = estimate - crit * unname(se_est),
    ci_upper = estimate + crit * unname(se_est),
    test_type = test_type
  )
}

# Internal: multi-coefficient Wald F (used for the global test in
# k > 2 categorical predictors). For CR* mode uses
# clubSandwich::Wald_test() with the HTZ (Hotelling-T-squared with
# Satterthwaite df) method; for classical / HC* uses the Wald F with
# df.residual.
compute_wald_test <- function(
  fit,
  coef_idx_set,
  vc,
  vcov_type,
  cluster = NULL
) {
  cf <- stats::coef(fit)
  beta_sub <- cf[coef_idx_set]
  q <- length(beta_sub)
  df_resid_classical <- stats::df.residual(fit)

  if (q == 0L) {
    return(list(
      statistic = NA_real_,
      df1 = NA_integer_,
      df2 = NA_integer_,
      p.value = NA_real_,
      test_type = NA_character_
    ))
  }

  # Resampling-based vcov: asymptotic chi^2 (Wald) test, df = q.
  if (vcov_type %in% c("bootstrap", "jackknife")) {
    vc_sub <- vc[coef_idx_set, coef_idx_set, drop = FALSE]
    chi2 <- tryCatch(
      as.numeric(crossprod(beta_sub, solve(vc_sub, beta_sub))),
      error = function(e) NA_real_
    )
    pval <- if (is.na(chi2) || !is.finite(chi2)) {
      NA_real_
    } else {
      stats::pchisq(chi2, df = q, lower.tail = FALSE)
    }
    return(list(
      statistic = chi2,
      df1 = as.integer(q),
      df2 = Inf,
      p.value = pval,
      test_type = "chi2"
    ))
  }

  if (startsWith(vcov_type, "CR") && !is.null(cluster)) {
    constraints <- tryCatch(
      clubSandwich::constrain_zero(coef_idx_set, coefs = cf),
      error = function(e) NULL
    )
    wt <- if (!is.null(constraints)) {
      tryCatch(
        clubSandwich::Wald_test(
          fit,
          constraints = constraints,
          vcov = vc,
          cluster = cluster,
          test = "HTZ"
        ),
        error = function(e) NULL
      )
    } else {
      NULL
    }
    if (
      !is.null(wt) &&
        is.data.frame(wt) &&
        nrow(wt) >= 1L &&
        all(c("Fstat", "df_num", "df_denom", "p_val") %in% names(wt))
    ) {
      return(list(
        statistic = unname(wt$Fstat[1]),
        df1 = as.integer(unname(wt$df_num[1])),
        df2 = as.double(unname(wt$df_denom[1])),
        p.value = unname(wt$p_val[1]),
        test_type = "F"
      ))
    }
  }

  # Classical / HC* path
  vc_sub <- vc[coef_idx_set, coef_idx_set, drop = FALSE]
  global_stat <- tryCatch(
    as.numeric(crossprod(beta_sub, solve(vc_sub, beta_sub)) / q),
    error = function(e) NA_real_
  )
  global_p <- if (is.na(global_stat) || !is.finite(global_stat)) {
    NA_real_
  } else {
    stats::pf(global_stat, q, df_resid_classical, lower.tail = FALSE)
  }
  list(
    statistic = global_stat,
    df1 = as.integer(q),
    df2 = as.double(df_resid_classical),
    p.value = global_p,
    test_type = "F"
  )
}


# One coef_test() for all coefficients, computed by the caller that loops
# over them and read in compute_coef_inference(cr_test = ). NULL when the
# CR* Satterthwaite path does not apply, FALSE when coef_test() fails.
.cr_coef_test <- function(fit, vc, vcov_type, cluster) {
  if (
    !startsWith(vcov_type, "CR") ||
      vcov_type == "CR1S" ||
      is.null(cluster) ||
      .df_in_force()
  ) {
    return(NULL)
  }
  tryCatch(
    clubSandwich::coef_test(
      fit,
      vcov = vc,
      cluster = cluster,
      test = "Satterthwaite"
    ),
    error = function(e) FALSE
  )
}

# Map coef name -> Satterthwaite df via clubSandwich::coef_test on the
# original glm. Returns NULL on failure (e.g., clubSandwich missing,
# coef_test errored). Caller falls back to z-asymptotic.
compute_satt_df_per_coef <- function(fit, vc, cluster) {
  ct <- tryCatch(
    clubSandwich::coef_test(
      fit,
      vcov = vc,
      cluster = cluster,
      test = "Satterthwaite"
    ),
    error = function(e) NULL
  )
  if (is.null(ct) || !is.data.frame(ct) || !"df_Satt" %in% names(ct)) {
    return(NULL)
  }
  setNames(as.numeric(ct$df_Satt), rownames(ct))
}


# ---- Robust-vcov capability (C2) ------------------------------------------

# Which `vcov` values table_regression() admits for a fit: the cell of its
# class in the registry (.REG_VCOV, read by .reg_vcov_values()), so a
# robust vcov the class cannot compute fails fast in
# validate_vcov_cluster_lists() with a spicy_unsupported_vcov error,
# instead of returning model-based SEs under a robust label (audit
# finding C2). "classical" is in every cell, so default calls never error.
#
# The cell is read at the level of the fit, except for the classes of
# .REG_VCOV_AT_COMPUTE, whose reduced state is refused where the variance
# is computed, with a reason of its own (.refuse_cr_nlme_contrasts(),
# .rms_robust_vcov()). The class is the first class of the fit, so a
# class outside the registry admitted by inheritance (a subclass of glm)
# keeps "classical"; .REG_VCOV_ALIAS names the subclasses that take the
# cell of their parent.
#
# Why the cells hold what they hold:
#   * lm alone takes "CR1S", Stata's `regress, vce(cluster)` (CR1S
#     scaling, t(G-1)): Stata's ML commands scale by G/(G-1) and report z,
#     so a glm "CR1S" would carry a false Stata label.
#   * ivreg: HC0 / HC1 and CR0-CR3 / CR1S, on which every engine agrees.
#     HC2-HC5 hang on a leverage 2SLS does not define uniquely: ivreg and
#     estimatr take that of the second stage, AER another, up to 6 percent
#     apart. A fit of ivreg::ivreg() has them on the second stage
#     (hatvalues.spicy_ivreg()), a fit of AER::ivreg() refuses them.
#     The resamplers refit an lm. rivreg: none, sandwich's scores leave
#     its robustness weights out.
#   * lmer and lme: clubSandwich CR*, with Satterthwaite df; lmer also the
#     Kenward-Roger variance (R/vcov_kenward_roger.R). glmer: none,
#     clubSandwich has no vcovCR method for glmerMod. glmmTMB: CR0 from its
#     own sandwich and CR1, its G/(G-1) scaling (R/vcov_glmmTMB.R), never
#     clubSandwich, whose vcovCR.default returned SEs ~360x deflated on a
#     Poisson random-intercept check (2026-08-05).
#   * coxph: the Lin-Wei sandwich, CR0. rms fits: rms::robcov(), CR0,
#     which needs the fit's x = TRUE, y = TRUE.
#   * survreg, tobit: CR0 and CR1 from survival's scores. gam / bam, betareg,
#     mlogit, multinom and the pscl fits: CR0 and CR1 by sandwich::vcovCL().
#     polr, clm, mblogit and a betareg of extended support: CR0 and CR1 from
#     scores formed here. The first three and multinom have HC0 from the same
#     scores. No other HC*: no hat values (pscl, multinom), or a meat vcovHC()
#     mis-scales (mlogit: nobs() counts the long-format rows, deflating SEs by
#     ~sqrt(J)). A clm whose link has an estimated parameter, and a
#     negative-binomial pscl fit, have no complete estimating functions.
#   * svyglm, svyolr, svycoxph: the design-based variance is the robust
#     one, and clustering belongs in svydesign(ids = ). clubSandwich has no
#     vcovCR.svyglm, and vcovCR.glm would ignore the design.
#   * vglm: HC0, CR0 and CR1 from the scores and the observed information of
#     the family (.vglm_robust_vcov()). No HC1, whose n/(n-k) is that of one
#     equation, and no estimator with a leverage. pvgam: none, a penalized
#     score does not sum to 0.
#   * rq: quantreg's own family. "classical" is nid (Hendricks-Koenker),
#     "bootstrap" boot.rq (with `cluster`, Hagemann's wild gradient). The
#     jackknife is inconsistent for non-smooth estimators.
#   * geeglm, lm_robust, iv_robust, fixest: the fit carries its variance.
.robust_vcov_support <- function(fit) {
  # A bundle of fits (`spicy_screen`): the request is forwarded to every
  # underlying fit, so the capability is what they all accept.
  if (inherits(fit, "spicy_screen")) {
    return(Reduce(intersect, lapply(fit$fits, .robust_vcov_support)))
  }
  cls <- .reg_vcov_class(fit)
  if (is.na(cls)) {
    return("classical")
  }
  .reg_vcov_values(cls, if (!cls %in% .REG_VCOV_AT_COMPUTE) fit)
}

# The subclasses that take the `vcov` cell of their registry class.
.REG_VCOV_ALIAS <- c(lmerModLmerTest = "lmerMod", bam = "gam")

# The classes whose reduced state is refused at the computation.
.REG_VCOV_AT_COMPUTE <- c("lme", "cph", "ols", "lrm", "Glm")

# The registry class whose `vcov` cell a fit reads: its first class, or
# the class it is an alias of; NA outside the registry.
.reg_vcov_class <- function(fit) {
  cls <- setdiff(class(fit), "spicy_vglm")[1L]
  if (cls %in% names(.REG_VCOV_ALIAS)) {
    cls <- .REG_VCOV_ALIAS[[cls]]
  }
  if (cls %in% names(.REG_VCOV)) cls else NA_character_
}

# The `vcov` values a message cites for a fit: `values`, those the fit
# accepts, and `others`, the values of its class it cannot take with the
# condition the registry gives them (`CR0 (classical only without x =
# TRUE, y = TRUE)`), NULL when there are none.
.vcov_cited <- function(fit) {
  # A bundle of fits cites the values every fit accepts, and the values
  # with a condition that its fits name.
  if (inherits(fit, "spicy_screen")) {
    cited <- lapply(fit$fits, .vcov_cited)
    others <- unique(unlist(lapply(cited, `[[`, "others")))
    return(list(
      values = Reduce(intersect, lapply(cited, `[[`, "values")),
      others = if (length(others) > 0L) paste(others, collapse = "; ")
    ))
  }
  cls <- .reg_vcov_class(fit)
  if (is.na(cls)) {
    return(list(values = "classical", others = NULL))
  }
  values <- .reg_vcov_values(cls, fit)
  rest <- setdiff(.reg_vcov_values(cls), values)
  cell <- .REG_VCOV[[cls]]
  others <- if (length(rest) > 0L) {
    why <- regmatches(cell, regexpr("(classical only|no )[^)]*", cell))
    # A cell with two conditions (plm: "classical only for a between
    # model, no CR2 or CR3 for an IV fit") cites the one that holds.
    clauses <- strsplit(why, ", (?=no )", perl = TRUE)[[1L]]
    if (length(clauses) > 1L) {
      why <- if (identical(values, "classical")) {
        clauses[[1L]]
      } else {
        clauses[grepl(rest[[1L]], clauses, fixed = TRUE)][1L]
      }
    }
    sprintf("%s (%s)", paste(rest, collapse = ", "), why)
  }
  list(values = values, others = others)
}

# The sentence of a refusal that lists the `vcov` values of a fit.
.vcov_supports_sentence <- function(fit) {
  v <- .vcov_cited(fit)
  if (is.null(v$others)) {
    return(sprintf(
      if (inherits(fit, "spicy_screen")) {
        "These models support: %s."
      } else {
        "This class supports: %s."
      },
      paste(v$values, collapse = ", ")
    ))
  }
  sprintf(
    "This fit supports: %s. Its class also supports %s.",
    paste(v$values, collapse = ", "),
    v$others
  )
}


# ---- quantreg::rq vcov backends -------------------------------------------

# Map spicy's vcov token onto summary.rq's se= method. "classical" (and
# the frame-level "model" alias) resolve to nid -- the class-native
# model-based default, per the svyglm survey-Taylor precedent: default
# calls never error, the footer names the estimator.
.rq_se_method <- function(type) {
  switch(
    type,
    "model" = ,
    "classical" = ,
    "nid" = "nid",
    "iid" = "iid",
    "ker" = "ker",
    "rank" = "rank",
    "bootstrap" = "boot",
    # The public validator gate already refuses these, but a
    # direct compute_model_vcov() caller must NOT silently get
    # the nid matrix under an HC* / CR* / jackknife label.
    spicy_abort(
      c(
        sprintf("`vcov = \"%s\"` is not available for `rq` models.", type),
        "i" = paste0(
          "Quantile regression supports: classical ",
          "(= nid), nid, iid, ker, rank, bootstrap."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  )
}


# One summary.rq() computation serving both the coefficient rows and the
# AME vcov: returns list(sm = the summary object, cov = named k x k
# matrix, se_method). For "boot", sm$B carries the replicate draws (one
# single draw feeds SE, percentile CI and the AME matrix alike --
# summary.rq(se = "boot") is seed-for-seed identical to boot.rq()).
# quantreg's sparsity warnings ("<k> non-positive fis") propagate.
.rq_vcov <- function(fit, type, cluster = NULL, boot_n = 1000L) {
  se_method <- .rq_se_method(type)
  if (identical(se_method, "rank")) {
    spicy_abort(
      c(
        paste0(
          "`vcov = \"rank\"` provides rank-inversion confidence ",
          "intervals only; no variance-covariance matrix exists."
        ),
        "i" = paste0(
          "Use `vcov = \"nid\"` (or \"bootstrap\") for ",
          "requests that need a vcov matrix (AME columns)."
        )
      ),
      class = "spicy_unsupported_vcov"
    )
  }
  .rq_summary(fit, se_method, cluster = cluster, boot_n = boot_n)
}


# Method-level worker (se_method is one of "nid" / "iid" / "ker" /
# "boot"): the frame builder calls this directly with its resolved
# method so coefficient rows and AME share one computation (and, for
# boot, ONE replicate draw).
.rq_summary <- function(fit, se_method, cluster = NULL, boot_n = 1000L) {
  if (identical(se_method, "boot")) {
    if (!is.null(fit$weights) && length(fit$weights) > 0L) {
      spicy_abort(
        c(
          "`vcov = \"bootstrap\"` is not available for weighted rq fits.",
          "i" = paste0(
            "The xy-pair / wild gradient resamplers do not ",
            "propagate observation weights; use ",
            "`vcov = \"nid\"` (weighted sandwich) instead."
          )
        ),
        class = "spicy_unsupported_vcov"
      )
    }
    # boot.rq directly, NOT summary.rq: the summary.rq boot-cluster
    # branch subsets the incoming cluster vector by object$na.action
    # itself (it expects ORIGINAL-data length), but spicy's resolution
    # pipeline has already aligned the vector to the fitted rows like
    # every other class -- a second subset would mis-align it and
    # boot.rq stops with "cluster is wrong length". Building x / y
    # ourselves keeps everything on the fitted rows, and the xy draw
    # is seed-for-seed identical to summary.rq's own boot path.
    mf <- stats::model.frame(fit)
    x <- stats::model.matrix(stats::terms(fit), mf)
    y <- stats::model.response(mf)
    Bo <- if (is.null(cluster)) {
      quantreg::boot.rq(x, y, tau = fit$tau, R = boot_n, bsmethod = "xy")
    } else {
      quantreg::boot.rq(x, y, tau = fit$tau, R = boot_n, cluster = cluster)
    }
    est <- stats::coef(fit)
    V0 <- stats::cov(Bo$B)
    sm <- list(
      coefficients = matrix(
        c(unname(est), sqrt(diag(V0))),
        ncol = 2L,
        dimnames = list(names(est), c("Value", "Std. Error"))
      ),
      B = Bo$B,
      cov = V0
    )
  } else {
    sm <- summary(fit, se = se_method, hs = TRUE, covariance = TRUE)
  }
  V <- as.matrix(sm$cov)
  nm <- names(stats::coef(fit))
  dimnames(V) <- list(nm, nm)
  list(sm = sm, cov = V, se_method = se_method)
}


# A clm whose link has a parameter of its own, estimated with the
# coefficients: its scores have no term for it here. The predicate of the clm
# cell of .REG_VCOV.
.clm_link_estimated <- function(fit) {
  fit$link %in% c("Aranda-Ordaz", "log-gamma")
}

# pscl fits with a negative-binomial part: zeroinfl(dist = "negbin"), and a
# hurdle whose count or zero part is "negbin". sandwich's estfun() methods
# for these classes return the scores of the count and zero coefficients
# and leave out the score of log(theta), while the bread is the
# coefficient block of the full inverse Hessian: the sandwich is not
# consistent. On glmmTMB::Salamanders, `count ~ mined + spp | mined`
# clustered by site, the CR1 SE of the zero-inflation `minedno` row was
# 2.56, against 1.19 for the full sandwich (glmmTMB's, which scores
# theta; 2026-11-04). Poisson and geometric fits have no theta and keep
# CR0 and CR1.
.pscl_is_negbin <- function(fit) {
  if (inherits(fit, "zeroinfl")) {
    return(identical(fit$dist, "negbin"))
  }
  inherits(fit, "hurdle") && "negbin" %in% unlist(fit$dist)
}

# A hurdle negbin in both parts: glmmTMB's zero hurdle is a logit, so the
# glmmTMB fit the hints point to has a different zero part.
.pscl_glmmTMB_zero_note <- function(fit) {
  if (inherits(fit, "hurdle") && identical(fit$dist$zero, "negbin")) {
    " glmmTMB's zero hurdle is binomial, as with `zero.dist = \"binomial\"`."
  } else {
    ""
  }
}

# The refusal of a sandwich-based token (HC*, CR*) for a negative-binomial
# pscl fit (.pscl_is_negbin()). Shared by the public gate and the compute
# path; `call` is the function the user called, so the error names it.
.pscl_negbin_refuse_vcov <- function(fit, type, call = rlang::caller_env()) {
  # A hurdle whose zero hurdle alone is negbin: glmmTMB has no such zero
  # part (its zero model is a logit), but the default binomial zero hurdle
  # keeps CR0 and CR1.
  zero_only <- !.pscl_count_is_negbin(fit)
  spicy_abort(
    c(
      if (zero_only) {
        sprintf(
          "`vcov = \"%s\"` is not available for a `hurdle` fit with a negative-binomial zero hurdle.",
          type
        )
      } else {
        sprintf(
          "`vcov = \"%s\"` is not available for a negative-binomial `%s` fit.",
          type,
          class(fit)[1L]
        )
      },
      "i" = paste0(
        "The sandwich of these fits leaves out the score of theta, so it ",
        "is not the full sandwich of the fit."
      ),
      "i" = if (zero_only) {
        paste0(
          "Refit with `zero.dist = \"binomial\"` (the default), which keeps ",
          "`vcov = \"CR0\"` and `\"CR1\"`."
        )
      } else {
        paste0(
          "Fit the model with glmmTMB, family `nbinom2` with `ziformula` ",
          "(`truncated_nbinom2` for a hurdle), for which spicy computes the ",
          "full sandwich with `vcov = \"CR0\"` or `\"CR1\"`.",
          .pscl_glmmTMB_zero_note(fit)
        )
      }
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# The classes whose cluster-robust matrix is sandwich::vcovCL(), or that same
# matrix from scores formed here (.weighted_cluster_vcov()). spicy calls
# vcovCL() with type = "HC0". cadjust = FALSE gives CR0; cadjust = TRUE scales
# it by G/(G-1), G the number of clusters, with no (n-1)/(n-k) factor. That is
# clubSandwich's CR1 (type = "HC1" would add the factor and give CR1S).
# vcovCL() has no bias-reduced variant for these classes (.cluster_tokens()).
# `bam` inherits "gam".
.VCOVCL_CLASSES <- c(
  "survreg",
  "gam",
  "polr",
  "clm",
  "betareg",
  "mlogit",
  "multinom",
  "mblogit",
  "zeroinfl",
  "hurdle"
)

# Those that have HC0 too, from the same scores (.score_rows()).
.SCORE_HC0_CLASSES <- c("polr", "clm", "multinom", "mblogit")

# Why a model fitted by maximum likelihood with several equations or
# cut-points has no other estimator than HC0 and the plain cluster
# sandwich; NULL for a value refused for another reason.
.ml_vcov_reason <- function(type) {
  if (identical(type, "HC1")) {
    paste0(
      "HC1 scales HC0 by n / (n - k), a factor defined for a model with ",
      "one equation."
    )
  } else if (identical(type, "CR1S")) {
    paste0(
      "\"CR1S\" is the scaling of a linear regression. For a model fitted by ",
      "maximum likelihood, Stata's `vce(cluster)` is \"CR1\"."
    )
  } else if (type %in% c(paste0("HC", 2:5), "CR2", "CR3")) {
    paste0(
      "This estimator corrects each residual by its leverage, which is not ",
      "defined for a model with several linear predictors."
    )
  }
}

# The rms classes whose cluster-robust matrix is rms::robcov().
.RMS_CR_CLASSES <- c("ols", "lrm", "cph", "Glm")

# The cluster-robust tokens of a class that computes the plain cluster
# sandwich, NULL for the classes of clubSandwich. Each token names what the
# class computes, verified against its backend:
#   * coxph (spicy's grouped-dfbeta cross-product, equal to
#     coxph(cluster = )$var) and the rms fits (rms::robcov(): the bread
#     times the cross-product of the cluster score sums times the bread)
#     apply no small-sample factor: CR0;
#   * the .VCOVCL_CLASSES: CR0 and CR1, its G/(G-1) scaling.
# The other CR* tokens are refused rather than mapped onto one of these
# (the published 0.13.0 accepted all four and computed it under each).
# cph inherits "coxph": both give CR0.
.cluster_tokens <- function(fit) {
  if (inherits(fit, c("coxph", .RMS_CR_CLASSES))) {
    return("CR0")
  }
  if (inherits(fit, .VCOVCL_CLASSES)) {
    return(c("CR0", "CR1"))
  }
  NULL
}

# The refusal of a CR* token other than those of a class that computes the
# plain cluster sandwich (.cluster_tokens()), and of HC1 to HC5 for the
# .SCORE_HC0_CLASSES. Shared by the public gate and the
# compute path; `call` is the function the user called, so the error
# names it.
.cluster_refuse_vcov <- function(fit, type, call = rlang::caller_env()) {
  why <- if (inherits(fit, .RMS_CR_CLASSES)) {
    paste0(
      "An rms fit has one cluster-robust estimator here: CR0, the sandwich ",
      "without a small-sample factor."
    )
  } else if (inherits(fit, "coxph")) {
    paste0(
      "The Lin-Wei sandwich of `coxph(cluster = )` is one cluster-robust ",
      "estimator, with no small-sample factor: CR0."
    )
  } else if (inherits(fit, "gam")) {
    # `bam` inherits "gam".
    paste0(
      "This small-sample correction is defined for a fit without a penalty. ",
      "The sandwich of a GAM rests on its penalized covariance: CR0, and ",
      "CR1, which scales it by G/(G-1)."
    )
  } else if (inherits(fit, "survreg") && type %in% c("CR2", "CR3")) {
    paste0(
      "This estimator corrects each residual by its leverage, which is not ",
      "defined for a censored response."
    )
  } else {
    .ml_vcov_reason(type)
  }
  spicy_abort(
    c(
      sprintf(
        "`vcov = \"%s\"` is not available for `%s` models.",
        type,
        class(fit)[1L]
      ),
      "i" = why,
      "i" = .vcov_supports_sentence(fit)
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}


# Recompute the inference columns (std_error, statistic, df, p_value, ci_lower,
# ci_upper, test_type) of a frame's B rows under a robust vcov, reusing the
# class-generic compute_model_vcov() + compute_coef_inference(). A no-op for the
# model-based default. Classes whose coef() is not the fixed-effect vector pass
# `estimates` (e.g. lme4::fixef(fit)). Estimates + row metadata are preserved;
# only the inference cells change. Shared by every non-lm/glm robust-capable
# method so the robust path is wired in exactly one place. A frame that
# already computed the matrix passes it as `vc` (glmmTMB: one sandwich for
# the whole frame).
.apply_robust_vcov_to_coefs <- function(
  coefs,
  fit,
  vcov_type,
  cluster,
  ci_level,
  test = "t",
  estimates = NULL,
  term_keys = NULL,
  vc = NULL
) {
  # No-op for the model-based defaults: the canon "model" (every class,
  # and the "classical" the user still types for it) and "survey-Taylor"
  # (the svyglm design-based default, whose SE .svyglm_coefs() already
  # computed and which compute_model_vcov() does not know).
  if (.is_model_vcov(vcov_type) || identical(vcov_type, "survey-Taylor")) {
    return(coefs)
  }
  vc <- vc %||% compute_model_vcov(fit, type = vcov_type, cluster = cluster)
  cf <- if (!is.null(estimates)) estimates else stats::coef(fit)
  # term_keys: per-row lookup keys into names(cf) when coefs$term is a
  # DISPLAY name that differs from the estimate/vcov naming -- multinom
  # prefixes term with "<outcome>: " while its vcov is keyed
  # "<outcome>:<term>". Defaults to coefs$term (every other class).
  keys <- term_keys %||% coefs$term
  b_rows <- which(coefs$estimate_type == "B" & !(coefs$is_ref %in% TRUE))
  cr_test <- if (length(b_rows)) .cr_coef_test(fit, vc, vcov_type, cluster)
  # The df of each coefficient, which `df` would replace.
  kr <- identical(vcov_type, .KR_VCOV) && !.df_in_force()
  for (r in b_rows) {
    idx <- match(keys[r], names(cf))
    if (is.na(idx)) {
      next
    }
    inf <- compute_coef_inference(
      fit,
      idx,
      vc,
      vcov_type,
      cluster,
      ci_level,
      test = test,
      df_resid = if (kr) .kr_ddf(as.numeric(seq_along(cf) == idx), fit, vc),
      estimates = cf,
      cr_test = cr_test
    )
    coefs$std_error[r] <- inf$se
    coefs$statistic[r] <- inf$statistic
    coefs$df[r] <- as.double(inf$df)
    coefs$p_value[r] <- inf$p.value
    coefs$ci_lower[r] <- inf$ci_lower
    coefs$ci_upper[r] <- inf$ci_upper
    coefs$test_type[r] <- inf$test_type
  }
  coefs
}

# Human-readable footer label for an applied robust vcov, mirroring the
# lm/glm footer (format_vcov_label_from_frame), through the same registry
# keys, so both read the same in every language. Used by the non-lm/glm
# methods to set info$vcov_label when a robust vcov is requested, so the
# footer names the estimator actually applied instead of the model-based
# default.
.robust_vcov_label <- function(
  vcov_type,
  cluster_name = NA_character_,
  estimator = NULL,
  df_set = FALSE
) {
  if (startsWith(vcov_type, "HC")) {
    return(spicy_fmt("note_vcov_hc", estimator %||% vcov_type))
  }
  if (startsWith(vcov_type, "CR")) {
    cl <- if (is.na(cluster_name) || !nzchar(cluster_name)) {
      spicy_str("note_vcov_cluster_vector")
    } else {
      spicy_fmt("note_vcov_cluster_named", cluster_name)
    }
    # CR1S tests on t(G - 1), which its label says. Under `df`
    # (`df_set`), the sentence on the tests does.
    if (identical(vcov_type, "CR1S") && !df_set) {
      return(spicy_fmt("note_vcov_cr1s", cl))
    }
    return(spicy_fmt("note_vcov_cr", estimator %||% vcov_type, cl))
  }
  if (identical(vcov_type, .KR_VCOV)) {
    return(spicy_str("note_vcov_kenward_roger"))
  }
  vcov_type
}


# Number of cluster entries a cluster-robust vcov expects for this fit: one per
# row of the score / residual matrix the sandwich sums over. For almost every
# class that equals stats::nobs(), but two classes need a class-specific count:
#   * survival::coxph: the Lin-Wei sandwich sums dfbeta residuals over clusters
#     with one dfbeta row per SUBJECT. Under censoring stats::nobs() is the EVENT
#     count, which is smaller -- using it would reject a correct subject-level
#     cluster and let a (wrong) event-length one crash in rowsum(). (rms::cph
#     also inherits "coxph" but its nobs() already counts subjects, and fit$n is
#     a c(censored, events) vector, so it is deliberately excluded here.)
#   * mlogit: estfun() is at the choice-situation level (one row per individual,
#     not per long-format alternative), so nobs() (the long count) is too big.
# Used by the orchestrator's cluster-length check (validate_vcov_cluster_lists).
.expected_cluster_length <- function(fit) {
  if (inherits(fit, "coxph") && !inherits(fit, "cph")) {
    n <- tryCatch(
      NROW(stats::residuals(fit, type = "dfbeta")),
      error = function(e) NA_integer_
    )
    if (is.finite(n)) {
      return(as.integer(n))
    }
    if (!is.null(fit$n)) return(as.integer(fit$n[length(fit$n)]))
  }
  # A panel model: one cluster per row it used, before any transformation
  # (nobs() counts the differences of a first-difference model and the
  # groups of a between model). resolve_cluster() aligns a vector given
  # on the rows of the data with these rows (.plm_cluster_spec()).
  if (inherits(fit, "plm")) {
    return(as.integer(nrow(stats::model.frame(fit))))
  }
  # A fit with rows of zero prior weight: one cluster per row of the fit,
  # those rows included, where nobs() leaves them out. A vector with one
  # value per row of positive weight is expanded before the check
  # (.cluster_on_weighted_rows()).
  zw <- .zero_weight_rows(fit)
  if (!is.null(zw)) {
    return(length(zw))
  }
  if (inherits(fit, "mlogit")) {
    n <- tryCatch(NROW(sandwich::estfun(fit)), error = function(e) NA_integer_)
    if (is.finite(n)) return(as.integer(n))
  }
  # nnet::multinom: stats::nobs() has no method (returns NA); estfun()
  # has one row per OBSERVATION, matching fit$fitted.values. A polr or a
  # clm: nobs() is the sum of its weights, and the clusters go by row, as
  # they do for an mblogit, which has one fitted value per category.
  if (inherits(fit, "mblogit")) {
    return(NROW(fit$model))
  }
  if (inherits(fit, c("multinom", "polr", "clm"))) {
    n <- NROW(fit$fitted.values)
    if (is.finite(n) && n > 0L) return(as.integer(n))
  }
  # rms fits: robcov() clusters over the design-matrix rows (= observations).
  # stats::nobs() has no method for some rms classes (e.g. Glm -> NA), so read
  # the row count off fit$x, which robust SE require to be present anyway.
  if (inherits(fit, c("ols", "lrm", "cph", "Glm")) && !is.null(fit[["x"]])) {
    return(as.integer(NROW(fit[["x"]])))
  }
  # pscl two-part models: stats::nobs() has no method; fit$n is the count.
  if (inherits(fit, c("zeroinfl", "hurdle"))) {
    return(as.integer(fit$n %||% NA_integer_))
  }
  # quantreg::rq: stats::nobs() has no method (returns NA); the wild
  # gradient cluster bootstrap wants one cluster value per observation.
  if (inherits(fit, "rq")) {
    n <- length(fit$residuals)
    if (is.finite(n) && n > 0L) return(as.integer(n))
  }
  n <- suppressWarnings(tryCatch(stats::nobs(fit), error = function(e) {
    NA_integer_
  }))
  if (is.null(n) || !is.finite(n)) {
    return(NA_integer_)
  }
  # Rounded: a nobs() that sums the weights of the fit is a float.
  as.integer(round(n))
}


# Validate a cluster vector's length against what this fit's cluster-robust vcov
# requires (.expected_cluster_length()), with a clear, class-aware error checked
# BEFORE any sandwich/clubSandwich call -- so we never surface their internal,
# LOCALE-DEPENDENT messages (e.g. sandwich's "number of observations ... do not
# match", which is translated on a non-English R). Single source of truth shared
# by the public validator (validate_vcov_cluster_lists) and the internal compute
# path (compute_model_vcov), so direct/internal callers fail just as cleanly as
# table_regression(). No-op unless `cluster` is an atomic vector of wrong length.
# A missing cluster id is not a cluster. Refuse it once, here, for every
# CR* backend -- because the three backends disagree about it and one of
# them disagrees silently.
#
#   * sandwich::vcovCL and clubSandwich::vcovCR refuse, loudly, naming
#     the two honest remedies.
#   * spicy's own Lin-Wei path for coxph sums dfbeta residuals with
#     rowsum(), which turns NA into its OWN GROUP. The result is a
#     cluster-robust variance for a sample in which the subjects with
#     unknown membership have been asserted to be correlated with each
#     other -- and it rendered, with a "cluster-robust (Lin-Wei)" footer.
#     Measured on survival::lung with 5 ids blanked: SE(age) 0.011231683
#     against 0.008065997 with the clusters intact, a 39% inflation, and
#     three clusters claimed where the data have two.
#
# The wording follows sandwich's, which states the two ways out.
.check_cluster_no_na <- function(
  fit,
  cluster,
  label = "`cluster`",
  call = rlang::caller_env()
) {
  if (is.null(cluster) || !is.atomic(cluster) || !anyNA(cluster)) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        "%s has %d missing value(s); a cluster-robust variance cannot be computed.",
        label,
        sum(is.na(cluster))
      ),
      "i" = paste0(
        "An observation with no cluster id belongs to no cluster: it can ",
        "neither be grouped nor left in place."
      ),
      "i" = paste0(
        "Refit the model without those observations, or impute the ",
        "missing ids, then pass the matching `cluster`."
      )
    ),
    class = "spicy_invalid_input",
    call = call
  )
}

# The cluster-robust variance in the form D M D: D the model variance and M
# the cross-product of the cluster sums of the scores (CR0), times G/(G-1)
# (CR1), each row's score weighted by its weight (sandwich::estfun()).
# It is the matrix sandwich::vcovCL() forms on an unweighted fit, for a
# class whose bread is n times its variance, and it counts no rows. These
# fits take it:
#   * a polr or a clm, whose scores are formed here (.cumulative_estfun()).
#     MASS counts a weighted polr by the sum of its weights (nobs()), and
#     vcovCL() pairs a bread scaled by that sum with one score per row: on
#     MASS::housing (72 rows, weights summing to 1681) it gave standard
#     errors of 12.7 to 16.9 where the expanded data give 0.096 to 0.153 (2026-12-09).
#     D M D is the variance of the expanded data, Stata's rule for
#     frequency weights under vce(cluster): "the same results as
#     unweighted observations duplicated the appropriate number of times"
#     ([P] _robust, Methods and formulas, p. 23, Stata 19), each copy of a
#     row in the cluster of the row;
#   * a multinom, whose variance is .multinom_vcov(). sandwich's
#     estfun.multinom() reads the weights in model.frame(), where nnet
#     keeps none: its scores were unweighted, and vcovCL() gave standard
#     errors of 0.09 to 0.43 on MASS::birthwt with weights of 1 to 3,
#     where the expanded data give 0.17 to 0.92 (sandwich 3.1-3, nnet
#     7.3-20, 2026-12-18). The scores are weighted here
#     (.multinom_weighted_estfun()), and D M D is the variance of the
#     expanded data, as for the polr above;
#   * a zeroinfl or a hurdle, whose variance is .pscl_vcov();
#   * a betareg with rows of zero weight, and any of the above with some.
#     vcovCL() counts them in n, against a model variance that leaves them
#     out (184/189 on the measure written above .ZERO_WEIGHT_CR_EXACT, 7 %
#     for multinom); D M D on the rows of positive weight, the clusters
#     counted there, equals the matrix of the fit without those rows (1e-14);
#   * an mblogit, whose scores are .mblogit_estfun();
#   * a betareg of extended support, whose scores are .betareg_estfun();
#   * a survreg or a tobit (.survreg_cluster_vcov()).
# NULL for any other fit, which takes vcovCL().
.weighted_cluster_vcov <- function(fit, cluster, type) {
  if (inherits(fit, "survreg")) {
    return(.survreg_cluster_vcov(fit, cluster, type))
  }
  zw <- .zero_weight_rows(fit)
  if (is.null(zw)) {
    dmd <- c("polr", "clm", "multinom", "mblogit", "zeroinfl", "hurdle")
    if (!inherits(fit, dmd) && !.betareg_is_extended(fit)) {
      return(NULL)
    }
    keep <- rep.int(TRUE, length(cluster))
  } else {
    if (
      !.reg_vcov_class(fit) %in%
        c("polr", "multinom", "mblogit", "betareg", "zeroinfl", "hurdle")
    ) {
      # The other classes are refused under zero weights before any
      # computation (.refuse_zero_weights_robust()).
      return(NULL) # nocov
    }
    keep <- !zw
  }
  .dmd_cluster_vcov(fit, .score_rows(fit), cluster, keep, type)
}

# The scores of a fit, one row per row of the fit, weights and offset
# counted.
.score_rows <- function(fit) {
  if (inherits(fit, "multinom")) {
    .multinom_weighted_estfun(fit)
  } else if (inherits(fit, c("polr", "clm"))) {
    .cumulative_estfun(fit)
  } else if (inherits(fit, "mblogit")) {
    .mblogit_estfun(fit)
  } else if (.betareg_is_extended(fit)) {
    .betareg_estfun(fit)
  } else {
    sandwich::estfun(fit)
  }
}

# The cluster-robust variance of a survreg, from survival's own dfbeta: the
# weighted scores times the model variance, `naive.var` for a fit that
# carries a robust one. Without the G/(G-1) of CR1, it is the variance of
# `survreg(cluster = , robust = TRUE)`. sandwich::estfun.survreg() (3.1-3)
# keeps the indicators of strata() in the design, has one column for the
# scales of all the strata and leaves the weights out of that column. On
# survival::lung (2026-12-29), the standard errors were up to 35 percent
# away with `strata(sex)`, and 6 percent with weights.
.survreg_cluster_vcov <- function(fit, cluster, type) {
  # One row per row of the fit under na.exclude too.
  fit$na.action <- NULL
  d <- stats::residuals(fit, type = "dfbeta", weighted = TRUE)
  .cluster_factor(cluster, type) *
    crossprod(rowsum(d, as.character(cluster), reorder = FALSE))
}

# The factor of CR1 on the cluster sandwich, 1 for CR0.
.cluster_factor <- function(cluster, type) {
  g <- length(unique(cluster))
  if (identical(type, "CR1")) g / (g - 1) else 1
}

# D M D from the scores `ef`, on the rows `keep`: CR0, or CR1.
.dmd_cluster_vcov <- function(fit, ef, cluster, keep, type) {
  cluster <- as.character(cluster[keep])
  u <- rowsum(ef[keep, , drop = FALSE], cluster, reorder = FALSE)
  .cluster_factor(cluster, type) * .dmd_vcov(fit, u)
}

# D M D, M the cross-product of `u`: the scores for HC0, their sums by
# cluster for CR0. The scores of an extended-support betareg are those of all
# its parameters, which `phi = FALSE` leaves out of vcov().
.dmd_vcov <- function(fit, u) {
  d <- if (.betareg_is_extended(fit)) {
    stats::vcov(fit, phi = TRUE)
  } else {
    .fit_vcov(fit)
  }
  if (all(is.na(d))) {
    stop(
      "The information matrix of the model is singular, or not positive ",
      "definite."
    )
  }
  nm <- colnames(u)
  if (!is.null(nm) && all(nm %in% rownames(d))) {
    d <- d[nm, nm, drop = FALSE]
  }
  # The cross-product of `u` D, positive by construction: in the product
  # D M D the rounding takes the small axes of an ill-conditioned fit, a year
  # and its square.
  crossprod(u %*% d)
}

# The distribution of the latent variable, its density and the derivative of
# the density, by link.
.CUMULATIVE_LINKS <- list(
  logit = list(
    p = stats::plogis,
    d = stats::dlogis,
    g = function(q) -stats::dlogis(q) * tanh(q / 2)
  ),
  probit = list(
    p = stats::pnorm,
    d = stats::dnorm,
    g = function(q) -q * stats::dnorm(q)
  ),
  cauchit = list(
    p = stats::pcauchy,
    d = stats::dcauchy,
    g = function(q) -2 * pi * q * stats::dcauchy(q)^2
  ),
  cloglog = list(
    p = function(q) -expm1(-exp(q)),
    d = function(q) exp(q - exp(q)),
    g = function(q) -exp(q - exp(q)) * expm1(q)
  ),
  loglog = list(
    p = function(q) exp(-exp(-q)),
    d = function(q) exp(-q - exp(-q)),
    g = function(q) exp(-q - exp(-q)) * expm1(-q)
  )
)

# The sign with which ordinal adds the `location` (X beta) or the `nominal`
# effects of a clm to its cut-points: clm.control().
.clm_sign <- function(fit, part) {
  default <- c(location = "negative", nominal = "positive")[[part]]
  sign <- fit$control[[paste0("sign.", part)]] %||% default
  if (identical(sign, "negative")) -1 else 1
}

# The offset of the terms `tt`, read in the model frame `mf`: that of a clm
# holds the offsets of its location and scale formulas.
.terms_offset <- function(tt, mf) {
  vars <- as.list(attr(tt, "variables"))[attr(tt, "offset") + 1L]
  Reduce(`+`, lapply(vars, function(v) mf[[deparse1(v)]]), 0)
}

# The scores of a polr or a clm, in the order of vcov(). sandwich's own
# (3.1-3) leave the offset out (the CR1 standard error of a slope was 1.04 to
# 4.1 times that of the sandwich written by hand, 2026-12-27) and stop on a
# loglog link, on scale or nominal terms and on structured thresholds. With
# u = (cut - eta) / sigma, sigma = exp(S zeta + offset), and cuts linear in
# the nominal terms and in the threshold parameters (the Jacobian fit$tJac),
# dp/du is the density at each end of the category. No column names: the location and the
# scale can give one name to their terms.
.cumulative_estfun <- function(fit) {
  clm <- inherits(fit, "clm")
  mf <- stats::model.frame(fit)
  mm <- stats::model.matrix(fit)
  X <- if (clm) {
    -.clm_sign(fit, "location") * mm$X[, -1L, drop = FALSE]
  } else {
    mm[, names(fit$coefficients), drop = FALSE]
  }
  one <- matrix(1, nrow(X), 1L)
  S <- ((if (clm) mm$S) %||% one)[, -1L, drop = FALSE]
  nom <- (if (clm) mm$NOM) %||% one
  nom[, -1L] <- .clm_sign(fit, "nominal") * nom[, -1L]
  alpha <- if (clm) fit$alpha else fit$zeta
  beta <- if (clm) fit$beta else fit$coefficients
  zeta <- if (clm) fit$zeta
  jac <- if (clm) fit$tJac else diag(length(alpha))
  link <- .CUMULATIVE_LINKS[[
    if (clm) fit$link else sub("logistic", "logit", fit$method)
  ]]
  if (is.null(link)) {
    stop("the link has a parameter of its own, estimated by the fit")
  }
  zero <- function(b) ifelse(is.na(b), 0, b)
  y <- as.integer(stats::model.response(mf))
  i <- seq_along(y)
  k <- nrow(jac)
  sigma <- exp(
    drop(S %*% zero(as.numeric(zeta))) + .terms_offset(fit$S.terms, mf)
  )
  eta <- drop(X %*% zero(as.numeric(beta))) + .terms_offset(fit$terms, mf)
  cuts <- nom %*%
    matrix(zero(alpha), ncol(nom), ncol(jac), byrow = TRUE) %*%
    t(jac)
  # The outer cut-points of ordinal (2026.7-26) are not infinite, which the
  # likelihood of a cauchit clm feels: pcauchy(1e5) is 1 - 3.2e-6.
  end <- if (clm) 1e5 else .Machine$double.xmax
  u <- (cbind(-end, cuts, end) - eta) / sigma
  hi <- u[cbind(i, y + 1L)]
  lo <- u[cbind(i, y)]
  p <- link$p(hi) - link$p(lo)
  # A part of the predictor not read here.
  fitted <- if (clm) fit$fitted.values else fit$fitted.values[cbind(i, y)]
  if (max(abs(p - fitted)) > 1e-6) {
    stop("the fitted probabilities are not those of its formulas")
  }
  w <- (stats::model.weights(mf) %||% 1) / p
  hi_d <- w * link$d(hi)
  lo_d <- w * link$d(lo)
  j <- seq_len(k)
  s_cut <- (hi_d * outer(y, j, `==`) - lo_d * outer(y - 1L, j, `==`)) / sigma
  s_cut <- s_cut %*% jac
  s_alpha <- do.call(
    cbind,
    lapply(seq_len(ncol(nom)), function(q) s_cut * nom[, q])
  )
  s_beta <- (lo_d - hi_d) / sigma * X
  s_u <- lo * lo_d - hi * hi_d
  if (!clm) {
    return(unname(cbind(s_beta, s_alpha)))
  }
  ef <- cbind(s_alpha, s_beta, s_u * S)
  unname(ef[, !is.na(c(alpha, beta, zeta)), drop = FALSE])
}

# The scores of a multinom, each row weighted by its case weight.
# sandwich::estfun.multinom() weights them by model.weights(model.frame()),
# which nnet leaves empty: the weights are applied here, unless a later
# version finds them there and has applied them already.
.multinom_weighted_estfun <- function(fit) {
  ef <- sandwich::estfun(fit)
  # nnet keeps the weights as a one-column matrix.
  w <- as.vector(fit$weights)
  in_frame <- tryCatch(
    stats::model.weights(stats::model.frame(fit)),
    error = function(e) NULL
  )
  if (is.null(w) || !is.null(in_frame) || length(w) != nrow(ef)) {
    # Guard for a later nnet or sandwich that applies the weights itself.
    return(ef) # nocov
  }
  ef * w
}

.check_cluster_length <- function(
  fit,
  cluster,
  label = "`cluster`",
  call = rlang::caller_env()
) {
  if (is.null(cluster) || !is.atomic(cluster)) {
    return(invisible(NULL))
  }
  n_exp <- .expected_cluster_length(fit)
  # If the required length can't be determined (NA), skip the check and let the
  # compute layer raise the appropriate error (e.g. rms without x/y).
  if (is.na(n_exp) || length(cluster) == n_exp) {
    return(invisible(NULL))
  }
  hint <- if (inherits(fit, "mlogit")) {
    paste0(
      "For mlogit, `cluster` is at the choice-situation level (one entry ",
      "per individual), not per long-format alternative."
    )
  } else if (inherits(fit, c("coxph", "cph"))) {
    paste0(
      "Cox cluster-robust SE need one `cluster` value per subject (row of ",
      "the model data), not per event."
    )
  } else if (!is.null(zw <- .zero_weight_rows(fit))) {
    sprintf(
      paste0(
        "Supply one `cluster` value per row of the fit (%d, the %d rows of ",
        "zero weight included) or per row of positive weight (%d)."
      ),
      length(zw),
      sum(zw),
      sum(!zw)
    )
  } else {
    "Supply one `cluster` value per observation."
  }
  spicy_abort(
    c(
      sprintf(
        "%s has length %d but the model requires length %d.",
        label,
        length(cluster),
        n_exp
      ),
      "i" = hint,
      "i" = if (length(cluster) > n_exp && !inherits(fit, "mlogit")) {
        paste0(
          "If the model dropped rows of its data (`subset`, missing ",
          "values), give the column name instead (`cluster = \"id\"` or ",
          "`cluster = ~id`): it is read on the rows the model used."
        )
      }
    ),
    class = "spicy_invalid_input",
    call = call
  )
}


# A coxph fit with time-transform terms (`tt()`) expands its rows, one per
# subject at risk at each event time, and survival computes no dfbeta
# residuals for it: residuals.coxph() stops on "subscript out of bounds"
# (survival 3.8-13), which the table gave as it came. The grouped-dfbeta
# sandwich below cannot be built after such a fit; its cluster-robust
# variance is the one coxph() computes itself with `cluster = `, which the
# table reports. Refused before the cluster is read (validate_vcov_arg()).
.coxph_has_tt <- function(fit) {
  !is.null(attr(fit$terms, "specials")$tt)
}

.coxph_refuse_tt_cluster <- function(fit, type, call = rlang::caller_env()) {
  if (
    !inherits(fit, "coxph") || !startsWith(type, "CR") || !.coxph_has_tt(fit)
  ) {
    return(invisible(NULL))
  }
  spicy_abort(
    c(
      sprintf(
        paste0(
          "`vcov = \"%s\"` is not available for a `coxph` fit with ",
          "time-transform `tt()` terms."
        ),
        type
      ),
      "x" = paste0(
        "The fit expands its rows, one per subject at risk at each event ",
        "time, and no dfbeta residuals are computed for it: the ",
        "cluster-robust variance cannot be built after the fit."
      ),
      "i" = paste0(
        "Fit the model with `cluster = ` in `coxph()`: the table then ",
        "reports its robust variance."
      )
    ),
    class = "spicy_unsupported_vcov",
    call = call
  )
}

# Cluster-robust vcov for a Cox PH fit: the Lin & Wei (1989) grouped-dfbeta
# sandwich -- identical to coxph(..., cluster=) / the survival package's robust
# fit$var. clubSandwich::vcovCR is deliberately NOT used (it returns a
# different, non-standard result for Cox); this matches the field standard.
.coxph_cluster_robust_vcov <- function(fit, cluster) {
  db <- stats::residuals(fit, type = "dfbeta")
  if (is.null(dim(db))) {
    db <- matrix(db, ncol = 1L)
  }
  rob <- crossprod(rowsum(db, cluster))
  nm <- names(stats::coef(fit))
  if (length(nm) == nrow(rob)) {
    dimnames(rob) <- list(nm, nm)
  }
  rob
}


# Cluster-robust vcov for an rms fit (ols / lrm / cph / Glm) via rms::robcov(),
# the package's native Huber-White cluster sandwich (the Lin-Wei estimator for
# cph -- identical to coxph(..., cluster=)). robcov() needs the fit to carry its
# design + response matrices (x = TRUE, y = TRUE); we surface a clear, actionable
# error when they are missing instead of rms's terse "did not specify x=TRUE in
# fit". Dimnames are normalized ("Intercept" -> "(Intercept)") to match the
# coefs frame's term column (see .rms_coef_named()).
# An rms fit without its model matrices: the predicate of the rms cells of
# .REG_VCOV.
.rms_lacks_xy <- function(fit) {
  is.null(fit[["x"]]) || is.null(fit[["y"]])
}

.rms_robust_vcov <- function(fit, cluster) {
  if (.rms_lacks_xy(fit)) {
    cl <- class(fit)[1L]
    spicy_abort(
      c(
        sprintf(
          "Cluster-robust SE for an rms `%s` fit need the model matrices.",
          cl
        ),
        "i" = sprintf(
          paste0(
            "Refit with `x = TRUE, y = TRUE` (e.g. ",
            "`%s(..., x = TRUE, y = TRUE)`) so rms::robcov() ",
            "can form the sandwich."
          ),
          cl
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  # robcov() takes vcov(fit) as the bread of its sandwich. On a fit already
  # passed through robcov() or bootcov(), or a cph() with a cluster() term,
  # that is a robust variance, and the sandwich would be built on a
  # sandwich: the bread is the model's variance (.rms_model_vcov()), which
  # bootcov() does not keep on an lrm or a Glm. robcov() stores the bread of an
  # ols divided by the residual variance, (X'X)^-1, and divides vcov(fit)
  # by it again: the model's variance is that matrix times RSS / df.
  if (.rms_has_own_vcov(fit)) {
    bread <- .rms_model_vcov(fit)
    if (is.null(bread)) {
      spicy_abort(
        c(
          sprintf(
            paste0(
              "`vcov = \"CR0\"` needs the model-based variance of this ",
              "`%s` fit, which rms::bootcov() did not keep."
            ),
            class(fit)[1L]
          ),
          "i" = paste0(
            "Pass the fit as it was before bootcov(), or keep its ",
            "bootstrap variance with the default `vcov`."
          )
        ),
        class = "spicy_unsupported_vcov"
      )
    }
    fit$var[] <- bread
    if (inherits(fit, "ols") && is.null(fit[["B"]])) {
      fit$var <- fit$var * sum(fit$residuals^2) / fit$df.residual
    }
  }
  # The user gives one cluster per row the model used (or per row of the
  # data, aligned by resolve_cluster()). rms::robcov() wants, for ols, lrm
  # and cph, one per row of the data before the rows with missing values
  # were deleted: its help (rms 8.3.0) assumes that naresid() restores
  # them "so that the rows of the score matrix coincide with cluster",
  # and it refuses one per row kept ("length of cluster (747) does not
  # match number of observations used in fit (753)"). A Glm takes one per
  # row kept. The rows `na.action$omit` lists (positions in the data after
  # `subset`) take a filler value: robcov() leaves them out again, and
  # refuses an NA there. Equal to robcov() on the fit without those rows
  # (2026-12-17, difference 0).
  omit <- .fit_na_action(fit)
  own <- inherits(fit, "Glm") || any(fit$weights != 1)
  if (
    !own &&
      is.numeric(omit) &&
      length(omit) > 0L &&
      length(cluster) == NROW(fit[["x"]])
  ) {
    full <- cluster[rep.int(1L, length(cluster) + length(omit))]
    full[-as.integer(omit)] <- cluster
    cluster <- full
  }
  # The scores of an lrm are taken at its linear predictors, which rms
  # stores without the offset (rms 8.3.0, 2026-12-27: they did not sum to
  # 0, and the standard error of an intercept was twice that of the glm).
  if (inherits(fit, "lrm") && !is.null(attr(fit$terms, "offset"))) {
    lp <- fit$linear.predictors
    fit$linear.predictors <- tryCatch(
      {
        off <- stats::model.offset(stats::model.frame(fit))
        stopifnot(length(off) == length(lp))
        lp + off
      },
      error = function(e) .abort_vcov_failed("CR0", e, "stats::model.frame()")
    )
  }
  V <- if (own) {
    .rms_cluster_sandwich(fit, cluster)
  } else {
    as.matrix(rms::robcov(fit, cluster = cluster)$var)
  }
  b <- stats::coef(fit)
  nm <- .rms_normalise_names(names(b)[!is.na(b)])
  if (length(nm) == nrow(V)) {
    dimnames(V) <- list(nm, nm)
  }
  V
}

# The sandwich of robcov() where its own is wrong (rms 8.3.0, 2026-12-27):
# it leaves the prior weights of an ols, an lrm and a cph out of their
# scores, and takes one dispersion in the scores of a Glm and another in
# their bread. Weighted scores here, and for the two families with a
# dispersion a bread without it. `cluster` has one value per row kept.
.rms_cluster_sandwich <- function(fit, cluster) {
  if (inherits(fit, "Glm")) {
    bread <- summary(.rms_as_glm(fit))$cov.unscaled
    u <- cbind(1, fit$x) * fit$residuals * fit$weights
    # A coefficient left out of the fit has no row in the bread.
    u <- u[, !is.na(stats::coef(fit)), drop = FALSE]
  } else {
    bread <- stats::vcov(fit, intercepts = "all")
    if (inherits(fit, "ols")) {
      bread <- bread / fit$stats[["Sigma"]]^2
    }
    fit$na.action <- NULL
    u <- as.matrix(stats::residuals(fit, type = "score")) * fit$weights
  }
  bread %*% crossprod(rowsum(u, as.character(cluster))) %*% bread
}

# rms names its intercept "Intercept"; the coefs frame uses "(Intercept)".
.rms_normalise_names <- function(nm) {
  nm[nm == "Intercept"] <- "(Intercept)"
  nm
}

# stats::coef(rms_fit) with the intercept renamed to match coefs$term, so the
# name-based robust-vcov application (.apply_robust_vcov_to_coefs) aligns rows.
.rms_coef_named <- function(fit) {
  cf <- stats::coef(fit)
  names(cf) <- .rms_normalise_names(names(cf))
  cf
}
