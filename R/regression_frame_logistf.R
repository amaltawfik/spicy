# ---------------------------------------------------------------------------
# as_regression_frame() methods for logistf::logistf(), flic() and flac().
#
# Firth's penalized-likelihood logistic regression (Firth 1993; Heinze and
# Schemper 2002) and its two corrections of the predicted probabilities,
# FLIC (intercept correction) and FLAC (added covariate; Puhr et al. 2017).
# The rows carry what the fit computed, never another inference:
#   * B and its standard error, from the covariance matrix of the fit;
#   * p and the interval as the fit gives them, row by row (`method.ci`):
#     the profile penalized likelihood under `pl = TRUE` (the default of
#     the package), Wald under `pl = FALSE`, nothing for a coefficient the
#     fit did not profile (`plconf`);
#   * the statistic of that p: z when every row is Wald, otherwise the
#     chi-square on 1 df of each row (a Wald row as z^2), as summary() of
#     the fit prints it.
# The intervals are at the level of the fit (1 - `alpha`): a table at
# another level is refused, since the profile cannot be recomputed here.
#
# flic() stores in `var` the inverse of X' diag(p) X where the information
# is X' diag(p (1 - p)) X (logistf 1.26.1, flic.default(); the interval of
# its own intercept uses the latter). The frame gives the slopes the
# standard errors and tests of the Firth fit they come from, and the
# intercept the variance of Puhr et al. (2017, section 2), on which it is
# tested by Wald (.logistf_vcov()). The fit does not give the covariance
# of that intercept with the slopes (section 5), which the AME needs: it
# is built in .flic_ame_vcov(), for the AME alone.
# ---------------------------------------------------------------------------

#' `as_regression_frame()` method for `logistf` fits (logistf::logistf()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.logistf <- function(
  fit,
  ci_level = 0.95,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  # logistf(flic = TRUE) corrects the intercept as flic() does and keeps
  # the class "logistf": its rows, title and note are those of a FLIC fit.
  if (isTRUE(fit$flic)) {
    class(fit) <- c("flic", class(fit))
  }
  .logistf_frame(fit, ci_level, show_columns, model_id)
}

#' `as_regression_frame()` method for `flic` fits (logistf::flic()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.flic <- function(
  fit,
  ci_level = 0.95,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .logistf_frame(fit, ci_level, show_columns, model_id)
}

#' `as_regression_frame()` method for `flac` fits (logistf::flac()).
#'
#' @keywords internal
#' @noRd
#' @export
as_regression_frame.flac <- function(
  fit,
  ci_level = 0.95,
  show_columns = character(0),
  model_id = "M1",
  ...
) {
  .logistf_frame(fit, ci_level, show_columns, model_id)
}


.check_logistf_available <- function() {
  .spicy_require("logistf", "A logistf fit")
}


# The three classes of the package and the method each one names: the
# English title prefix (the key of its translation), and the method of
# its profile intervals in the note.
.logistf_is_firth <- function(fit) {
  inherits(fit, c("flic", "flac")) || !isFALSE(fit$firth)
}

.logistf_title_prefix <- function(fit) {
  if (inherits(fit, "flic")) {
    return("Firth logistic regression with intercept correction (FLIC)")
  }
  if (inherits(fit, "flac")) {
    return("Firth logistic regression with added covariate (FLAC)")
  }
  if (.logistf_is_firth(fit)) {
    "Firth logistic regression"
  } else {
    "Logistic regression"
  }
}


# The inference of each coefficient, as `method.ci` names it: "profile",
# "wald" or "none" (a coefficient `plconf` left out, whose p and bounds
# the fit stores as 0).
.logistf_row_methods <- function(fit) {
  m <- as.character(fit$method.ci)
  out <- ifelse(
    grepl("^Profile", m),
    "profile",
    ifelse(m == "Wald", "wald", "none")
  )
  out[is.na(out)] <- "none"
  out
}


# A flic() or flac() fit with its terms where stats::terms() looks for them:
# logistf puts the names of the coefficients there (.spicy_get_terms()).
.logistf_with_terms <- function(fit) {
  if (inherits(fit, c("flic", "flac")) && !inherits(fit, "logistf")) {
    fit$terms <- .spicy_get_terms(fit) %||% fit$terms
  }
  fit
}


# Whether the fit has an offset, in its formula or by its `offset`
# argument.
.logistf_has_offset <- function(fit) {
  !is.null(fit[["call"]][["offset"]]) ||
    !is.null(tryCatch(
      attr(stats::terms(fit$formula), "offset"),
      error = function(e) NULL
    ))
}

# flac() takes an offset and fits the augmented data without it (logistf
# 1.26.1), without a word. Its linear predictors tell, or its call when the
# design is not known.
.flac_offset_left_out <- function(fit) {
  if (!inherits(fit, "flac")) {
    return(FALSE)
  }
  k <- .logistf_design(fit)$offsets
  if (is.null(k)) .logistf_has_offset(fit) else k == 0
}

# logistf(flic = TRUE), which counts it, leaves the case weights out
# (.logistf_check_flic_intercept()).
.flac_warn_offset <- function(fit) {
  if (.flac_offset_left_out(fit)) {
    w <- .logistf_design(fit)$w
    spicy_warn(
      c(
        "`flac()` left the offset out of the fit.",
        "i" = if (any(w != w[1L])) {
          "Tabulate the `logistf()` fit, which counts it."
        } else {
          "Fit the model with `logistf(flic = TRUE)`, which counts it."
        }
      ),
      class = "spicy_caveat"
    )
  }
}


# Tjur's R-squared of the predicted probabilities of the fit (those of
# FLIC and FLAC are the corrected ones), each row counted by its case
# weight. NA when the outcome is not stored (`model = FALSE` of a flic or
# flac fit).
.logistf_tjur <- function(fit, w) {
  y <- fit$y %||%
    (if (is.data.frame(fit$model)) stats::model.response(fit$model))
  p <- .logistf_fitted(fit)
  if (is.null(y) || length(y) != length(p)) {
    return(NA_real_)
  }
  if (is.factor(y)) {
    y <- y != levels(y)[1L]
  }
  .tjur_d(as.numeric(y), w %||% rep(1, length(p)), p)
}


# The predicted probabilities. `predict` of flic(fit) holds others when `fit`
# was made under other contrasts than those then in force.
.logistf_fitted <- function(fit) {
  stats::plogis(as.numeric(fit$linear.predictors))
}


# The model frame, the design matrix and the case weights of the fit. NULL
# when the fit was made with `model = FALSE`. The fit does not keep the
# contrasts of its factors: the design is the one that gives its linear
# predictors, under the option in force, or else under another pair of the
# contrasts R has, then in `contrasts`. `coding_lost`: none gives them.
# `offsets`: how many times they count the offset (.logistf_offsets()).
.logistf_design <- function(fit) {
  mf <- fit$model
  if (!is.data.frame(mf)) {
    return(NULL)
  }
  design <- function() stats::model.matrix(attr(mf, "terms"), mf)
  X <- design()
  d <- list(mf = mf, X = X, w = mf[["(weights)"]] %||% rep(1, nrow(X)))
  d$offsets <- .logistf_offsets(fit, X)
  if (!is.null(d$offsets) || is.null(attr(X, "contrasts"))) {
    return(d)
  }
  old <- options("contrasts")
  on.exit(options(old))
  for (contrasts in .contrast_pairs(mf)) {
    options(contrasts = contrasts)
    X <- tryCatch(design(), error = function(e) NULL)
    offsets <- .logistf_offsets(fit, X)
    if (!is.null(offsets)) {
      d[c("X", "offsets", "contrasts")] <- list(X, offsets, contrasts)
      return(d)
    }
  }
  d$coding_lost <- TRUE
  d
}

# How many times the linear predictors of the fit count its offset (logistf
# 1.26.1: once, twice for flic(), never for flac()), 1 without an offset;
# NULL when the design `X` does not give them.
.logistf_offsets <- function(fit, X) {
  b <- stats::coef(fit)
  if (!identical(colnames(X), names(b))) {
    return(NULL)
  }
  eta <- as.numeric(fit$linear.predictors)
  gap <- eta - drop(X %*% b)
  off <- stats::model.offset(fit$model) %||% 0
  Find(
    function(k) isTRUE(max(abs(gap - k * off)) <= 1e-7 * (1 + max(abs(eta)))),
    c(1, 2, 0)
  )
}

# The contrasts R has for an unordered and, when the model frame `mf` holds one,
# an ordered factor, as `options(contrasts = )` takes them.
.contrast_pairs <- function(mf) {
  own <- c(
    "contr.treatment",
    "contr.sum",
    "contr.helmert",
    "contr.SAS",
    "contr.poly"
  )
  ordered <- getOption("contrasts")[[2L]]
  if (any(vapply(mf, is.ordered, NA))) {
    ordered <- union(ordered, own)
  }
  unlist(lapply(ordered, function(o) lapply(own, c, o)), recursive = FALSE)
}

# Those the factors of the fit were coded by.
.logistf_contrasts <- function(fit) {
  .logistf_design(fit)$contrasts %||% getOption("contrasts")
}

# Why nothing is computed on a design whose coding is lost, and what to do.
.LOGISTF_CODING_LOST <- paste0(
  "its factors were coded by other contrasts than those of ",
  "`options(contrasts = )`, and the fit does not keep them"
)
.HINT_LOGISTF_CODING <-
  "Set `options(contrasts = )` as it was when the model was fitted."


# FLIC corrects an intercept, and FLAC estimates one. In a model without it,
# logistf 1.26.1 puts one in the place of its first coefficient, which the
# fit no longer has.
.logistf_check_intercept <- function(fit) {
  tt <- stats::terms(fit$formula, allowDotAsName = TRUE)
  if (!inherits(fit, c("flic", "flac")) || attr(tt, "intercept") == 1L) {
    return(invisible(NULL))
  }
  method <- if (inherits(fit, "flic")) "FLIC" else "FLAC"
  spicy_abort(
    c(
      sprintf("A %s fit needs an intercept, and its formula has none.", method),
      "x" = "The fit has one in the place of its first coefficient.",
      "i" = paste0(
        "Fit the model with its intercept, or tabulate the `logistf()` fit, ",
        "without the correction."
      )
    ),
    class = "spicy_unsupported"
  )
}


# FLIC sets the intercept so that the mean predicted probability is the
# proportion observed (Puhr et al. 2017, section 2). Two fits of logistf
# 1.26.1 do not:
#   * flic() counts an offset twice, added to linear predictors that
#     contain it;
#   * logistf(flic = TRUE) leaves the case weights out of the intercept.
# Each does what the other does not, so a model with both has no FLIC fit.
# The refusal reads the property: a fit that has it is tabulated.
.logistf_check_flic_intercept <- function(fit, d) {
  y <- stats::model.response(d$mf)
  if (is.factor(y)) {
    y <- y != levels(y)[1L]
  }
  off <- stats::model.offset(d$mf)
  eta <- drop(d$X %*% stats::coef(fit)) + (off %||% 0)
  w <- d$w / sum(d$w)
  observed <- sum(w * as.numeric(y))
  predicted <- sum(w * stats::plogis(eta))
  if (abs(observed - predicted) <= 1e-4) {
    return(invisible(NULL))
  }
  weighted <- any(d$w != d$w[1L])
  unweighted <- inherits(fit, "logistf") && weighted
  twice <- !inherits(fit, "logistf") && !is.null(off)
  spicy_abort(
    c(
      "The intercept of this FLIC fit is not the one FLIC defines.",
      "x" = sprintf(
        "Its mean predicted probability is %.3f, for %.3f observed.",
        predicted,
        observed
      ),
      "i" = if (unweighted) {
        "`logistf(flic = TRUE)` leaves the case weights out of the intercept."
      } else if (twice) {
        "`flic()` counts the offset twice."
      },
      "i" = if (!is.null(off) && weighted) {
        paste0(
          "With an offset and weights, neither `flic()` nor ",
          "`logistf(flic = TRUE)` gives it: tabulate the `logistf()` fit ",
          "without the correction."
        )
      } else if (unweighted) {
        "Use `flic()` on the `logistf()` fit, which counts the weights."
      } else if (twice) {
        "Fit the model with `logistf(flic = TRUE)`, which counts it once."
      }
    ),
    class = "spicy_unsupported"
  )
}


# The covariance matrix of the coefficients, named. A flic fit (Puhr et
# al. 2017, section 2): its slopes are those of the Firth fit, with the
# covariance of that fit, refitted on the stored design (same weights,
# offset and control); its intercept has the variance of the upper-left
# entry of (X' W X)^-1, W = w p (1 - p) at the FLIC predictions. The
# covariance of the intercept with the slopes is not given by the fit
# (section 5) and is NA (.flic_ame_vcov() builds it for the AME).
.logistf_vcov <- function(fit) {
  nm <- names(stats::coef(fit))
  if (inherits(fit, "flic")) {
    d <- .logistf_design(fit)
    if (is.null(d)) {
      spicy_abort(
        c(
          "A `flic` fit made with `model = FALSE` cannot be tabulated.",
          "i" = paste0(
            "Its standard errors are computed from its model frame, ",
            "which `model = FALSE` does not keep."
          ),
          "i" = "Refit with `model = TRUE` (the default)."
        ),
        class = "spicy_unsupported"
      )
    }
    if (isTRUE(d$coding_lost)) {
      spicy_abort(
        c(
          paste0(
            "The standard errors of this `flic` fit cannot be computed: ",
            .LOGISTF_CODING_LOST,
            "."
          ),
          "i" = .HINT_LOGISTF_CODING
        ),
        class = "spicy_unsupported"
      )
    }
    .logistf_check_flic_intercept(fit, d)
    p <- .logistf_fitted(fit)
    V0 <- .inverse_information(crossprod(d$X, d$X * (d$w * p * (1 - p))))
    fl <- .logistf_design_fit(fit, d$X, firth = TRUE)
    i0 <- match("(Intercept)", nm)
    b_fl <- if (is.null(fl$reason)) unname(fl$fit$coefficients)
    # The slopes are compared on the scale of the linear predictors.
    gap <- if (!is.null(b_fl)) {
      d$X[, -i0, drop = FALSE] %*% (b_fl - stats::coef(fit))[-i0]
    }
    if (
      is.null(gap) ||
        max(abs(gap)) > 1e-6 * max(1, abs(fit$linear.predictors))
    ) {
      spicy_abort(
        c(
          "The standard errors of this `flic` fit cannot be computed.",
          "i" = paste0(
            "Its slopes are those of a Firth fit, refitted here on its ",
            "design, which ",
            if (is.null(b_fl)) {
              sub("^its refit ", "", fl$reason)
            } else {
              "did not give them back"
            },
            "."
          )
        ),
        class = "spicy_unsupported"
      )
    }
    V <- as.matrix(fl$fit$var)
    V[i0, ] <- NA_real_
    V[, i0] <- NA_real_
    V[i0, i0] <- V0[i0, i0]
  } else {
    V <- as.matrix(fit$var)
  }
  dimnames(V) <- list(nm, nm)
  V
}


# The covariance matrix the AME of a flic fit rests on: `V`, that of
# .logistf_vcov(), its intercept row computed as in a logistic regression
# fitted by maximum likelihood. The intercept b0 solves
# sum(w (y - p)) = 0 at the slopes b of the Firth fit. With
# wt = w p (1 - p) at the FLIC predictions, s = sum(wt), g = X_b' wt / s
# and V_b the covariance of the slopes, to first order
#   cov(b0, b) = -V_b g,  var(b0) = 1 / s + g' V_b g,
# the inverse of the information by blocks, V_b in the place of the block
# of the slopes. In a simulation of eight designs, the 95% interval of the
# AME covered as often as that of the FLAC fit, within half a point.
.flic_ame_vcov <- function(fit, V) {
  d <- .logistf_design(fit)
  i0 <- match("(Intercept)", rownames(V))
  p <- .logistf_fitted(fit)
  wt <- d$w * p * (1 - p)
  g <- drop(crossprod(d$X[, -i0, drop = FALSE], wt)) / sum(wt)
  Vb_g <- drop(V[-i0, -i0, drop = FALSE] %*% g)
  V[i0, -i0] <- -Vb_g
  V[-i0, i0] <- -Vb_g
  V[i0, i0] <- 1 / sum(wt) + sum(g * Vb_g)
  V
}


# A flic fit made from a logistf fit keeps a call without `data`, where every
# reader of the data of a fit looks for them: those of that fit are put
# there, the data frame itself, evaluated once. The expression of these data
# (.logistf_data_exprs()) and the data are looked for where the formula was
# written, in the workspace and in the calls that led to spicy. They are those
# of the fit when they hold its rows and give its predictions, their factors
# on its levels. The fit is returned as it is when none do: the AME then
# reads the model frame.
.flic_with_data <- function(fit) {
  from <- if (inherits(fit, "flic")) fit$call[["lfobject"]]
  if (is.null(from) || !is.null(fit$call$data)) {
    return(fit)
  }
  # Its predictions on the data are to be its fitted values.
  old <- options(contrasts = .logistf_contrasts(fit))
  on.exit(options(old))
  envs <- unique(Filter(
    is.environment,
    c(list(environment(fit$formula), globalenv()), .calling_envs())
  ))
  for (expr in .logistf_data_exprs(from, envs)) {
    for (env in envs) {
      d <- .keeping_seed(suppressWarnings(
        tryCatch(eval(expr, env), error = function(e) NULL)
      ))
      if (!is.data.frame(d)) {
        next
      }
      attr(d, "spicy_expr") <- expr
      out <- fit
      out$call$data <- d
      out <- .fit_on_own_levels(out)
      rows <- .logistf_ame_rows(out)
      if (
        !is.null(rows) &&
          is.null(.ame_data_check(out, rows)) &&
          !is.null(.ame_data_predict(out, rows))
      ) {
        return(out)
      }
    }
  }
  fit
}

# The `data` of the logistf fit `from`, what flic() was given, as they are
# written: in the call of logistf(), in that of the fit a name stands for
# in one of `envs`, or in update(), else in the fit it was given. No model is
# fitted: any other call, a function of the user, tells nothing.
.logistf_data_exprs <- function(from, envs) {
  # NULL for a call that holds the `...` of a function that is over.
  matched <- function(fun) {
    tryCatch(match.call(fun, from), error = function(e) NULL)
  }
  if (.call_is(from, "logistf")) {
    return(list(matched(logistf::logistf)$data))
  }
  if (.call_is(from, "update")) {
    cl <- matched(stats::update.default)
    return(
      if (is.null(cl$data)) {
        .logistf_data_exprs(cl$object, envs)
      } else {
        list(cl$data)
      }
    )
  }
  if (is.call(from) && !.call_name(from) %in% c("$", "[[", "@", "(")) {
    return(NULL)
  }
  fits <- lapply(envs, function(env) {
    tryCatch(eval(from, env), error = function(e) NULL)
  })
  lapply(Filter(function(f) inherits(f, "logistf"), fits), function(f) {
    f$call$data
  })
}

# The value of `expr`, the generator of random numbers left as it was.
.keeping_seed <- function(expr) {
  rng <- .p_family_rng_save()
  on.exit({
    .p_family_rng_restore(rng)
    .p_family_rng_finish(rng)
  })
  expr
}


# logistf(), flic() and flac() take no `subset` (logistf 1.26.1): one
# given goes into `...`, and the fit uses every row. The rows it used are
# those of its model frame, named by the row names of the data; without a
# model frame (`model = FALSE`), its n. A flic() or flac() fit made from
# a logistf fit (`flic(fit)`) keeps its own call, which has no `subset`:
# no warning, the call of the first fit being gone.
.logistf_warn_ignored_subset <- function(fit) {
  if (is.null(fit$call[["subset"]])) {
    return(invisible(NULL))
  }
  .warn_ignored_subset(
    fit,
    title = sprintf(
      "This `%s` fit did not apply its `subset`.",
      class(fit)[1L]
    ),
    used = if (is.data.frame(fit$model)) rownames(fit$model),
    n_used = fit$n %||% length(fit$linear.predictors),
    env = environment(fit$formula)
  )
}


# The level of the intervals of the fit, and the refusal of another one.
.logistf_check_level <- function(fit, ci_level) {
  level <- 1 - (fit$alpha %||% 0.05)
  if (abs(level - ci_level) > 1e-8) {
    spicy_abort(
      c(
        sprintf(
          "`ci_level = %s` differs from the level of this `%s` fit (%s).",
          format(ci_level),
          class(fit)[1L],
          format(level)
        ),
        "i" = paste0(
          "Its intervals are those the fit computed (profile penalized ",
          "likelihood by default), which the table does not recompute."
        ),
        "i" = sprintf(
          "Refit with `alpha = %s`, or leave `ci_level` at %s.",
          format(1 - ci_level),
          format(level)
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  invisible(level)
}


.logistf_frame <- function(fit, ci_level, show_columns, model_id) {
  .check_logistf_available()
  fit <- .logistf_with_terms(fit)
  .logistf_check_level(fit, ci_level)
  .logistf_warn_ignored_subset(fit)
  .logistf_check_intercept(fit)
  .flac_warn_offset(fit)
  # predict(), which the AME calls, and the refits code the factors by the
  # option in force.
  old <- options(contrasts = .logistf_contrasts(fit))
  on.exit(options(old))
  nm <- names(stats::coef(fit))
  est <- unname(stats::coef(fit))
  V <- .logistf_vcov(fit)
  se <- sqrt(diag(V))
  method <- .logistf_row_methods(fit)
  p <- as.numeric(fit$prob)
  lo <- as.numeric(fit$ci.lower)
  hi <- as.numeric(fit$ci.upper)
  # The flic intercept: Wald on its own standard error (the fit's interval;
  # its stored p is that of the offset glm, on another standard error).
  zc <- stats::qnorm(0.5 + ci_level / 2)
  if (inherits(fit, "flic")) {
    i0 <- which(nm == "(Intercept)" & method == "wald")
    p[i0] <- 2 * stats::pnorm(-abs(est[i0] / se[i0]))
    lo[i0] <- est[i0] - zc * se[i0]
    hi[i0] <- est[i0] + zc * se[i0]
  }
  none <- method == "none"
  p[none] <- NA_real_
  lo[none] <- NA_real_
  hi[none] <- NA_real_
  # The statistic of the p shown: z when every row is Wald, the chi-square
  # on 1 df otherwise, a Wald row giving z^2.
  z <- est / se
  all_wald <- all(method[!none] == "wald")
  stat <- if (all_wald) {
    z
  } else {
    ifelse(
      method == "wald",
      z^2,
      stats::qchisq(p, 1, lower.tail = FALSE)
    )
  }
  stat[none | !is.finite(stat)] <- NA_real_
  test <- if (all_wald) "z" else "X2"

  factor_meta <- detect_factor_term_meta(fit)
  ft <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_term %||% NA_character_,
    character(1)
  )
  lvl <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_level %||% NA_character_,
    character(1)
  )
  pos <- vapply(
    nm,
    function(n) factor_meta[[n]]$factor_level_pos %||% NA_integer_,
    integer(1)
  )
  coefs <- data.frame(
    term = nm,
    parent_var = ifelse(is.na(ft), nm, ft),
    label = ifelse(is.na(lvl), nm, lvl),
    factor_level_pos = as.integer(pos),
    is_ref = rep(FALSE, length(nm)),
    estimate_type = rep("B", length(nm)),
    estimate = est,
    std_error = unname(se),
    df = rep(if (all_wald) Inf else 1, length(nm)),
    statistic = unname(stat),
    p_value = p,
    ci_lower = lo,
    ci_upper = hi,
    test_type = ifelse(none, NA_character_, test),
    stringsAsFactors = FALSE
  )
  ref_rows <- .betareg_reference_rows(fit)
  if (nrow(ref_rows) > 0L) {
    coefs <- rbind(coefs, ref_rows)
  }
  # The AME: marginaleffects on the predictions of the fit (those of FLIC
  # and FLAC are the corrected ones), Wald by the delta method on the
  # covariance matrix above, completed for FLIC. The `var` of a flic fit is
  # not its covariance matrix: the AME is given the fit with the right one.
  fit_ame <- fit
  V_ame <- V
  if (inherits(fit, "flic") && any(.AME_COLUMN_TOKENS %in% show_columns)) {
    fit_ame <- .flic_with_data(fit)
    V_ame <- .flic_ame_vcov(fit, V)
    fit_ame$var <- V_ame
  }
  coefs <- .attach_ame_to_frame_coefs(
    coefs,
    fit_ame,
    ci_level,
    show_columns,
    vcov_type = "model",
    vcov_matrix = V_ame
  )
  # The term-level test: the penalized likelihood-ratio test of the fit
  # (`drop1()`), for a logistf fit.
  coefs <- .logistf_partial_chi2(coefs, fit, show_columns, model_id)

  dv <- .fit_dv(fit)
  w <- fit$model[["(weights)"]]
  firth <- .logistf_is_firth(fit)
  # The rows of positive weight: a row of weight 0 is not an observation.
  pos <- .positive_weight_rows(w)
  n_obs <- if (is.null(pos)) length(fit$linear.predictors) else sum(pos)
  info <- list(
    class = class(fit)[1L],
    family = list(family = "binomial", link = "logit"),
    dv = dv,
    dv_label = .extract_dv_label(fit, dv),
    n_obs = n_obs,
    n_groups = NULL,
    weights_kind = if (.has_real_weights(w)) "case" else "none",
    random_effects = empty_random_effects(),
    # n by default. The penalized log-likelihood is not a log-likelihood,
    # and no R-squared or information criterion rests on it. Tjur's
    # R-squared, a difference of mean predicted probabilities, rests on
    # none and is given on request, as for a bias-reduced glm.
    fit_stats = list(
      nobs = n_obs,
      pseudo_r2_tjur = .logistf_tjur(fit, w)
    ),
    vcov_kind = "model",
    vcov_label = spicy_str(
      # The fit's `var`: the inverse Fisher information of the augmented
      # data, for a Firth fit and for FLAC (note_vcov_augmented_data);
      # that of the data for a logistf fit without the penalty.
      if (inherits(fit, "flic")) {
        "note_vcov_flic"
      } else if (inherits(fit, "flac") || firth) {
        "note_vcov_augmented_data"
      } else {
        "note_vcov_classical_glm"
      }
    ),
    ci_level = as.numeric(ci_level),
    ci_method = if (all_wald) "wald" else "fit_profile",
    supports = list(
      ame = TRUE,
      partial_effect_size = inherits(fit, "logistf"),
      classical_r2 = FALSE,
      nested_lrt = FALSE,
      exponentiate = TRUE,
      standardise_refit = FALSE
    ),
    extras = list(
      title_prefix = .logistf_title_prefix(fit),
      # What the inference note says of the rows (.logistf_inference_note()).
      logistf_inference = list(
        profile = if (firth && !inherits(fit, "flac")) {
          "penalized"
        } else {
          "likelihood"
        },
        wald_terms = nm[method == "wald"],
        none_terms = nm[none],
        all_wald = all_wald
      ),
      # The predicted probabilities of a Firth fit are biased toward 0.5:
      # said under its AME (`note_ame_firth`). FLIC and FLAC correct them.
      firth_predictions = inherits(fit, "logistf") &&
        !inherits(fit, "flic") &&
        firth,
      # Where the variance of a FLIC AME comes from (.flic_ame_vcov()):
      # said under it.
      flic_ame = inherits(fit, "flic"),
      partial_chi2_test = if (inherits(fit, "logistf")) {
        if (firth) "plrt" else "lrt"
      }
    )
  )
  new_regression_frame(coefs, info, fit)
}


# The partial chi-square of each term of a logistf fit: the penalized
# likelihood-ratio test of logistf::logistftest(), which maximizes the
# penalized likelihood of the model under the constraint that the
# coefficients of the term are 0, the penalty kept that of the model
# (the test of anova(method = "nested") and drop1(); ?anova.logistf: the
# difference of two penalized likelihoods each with its own penalty,
# method = "PLR", "is considered less accurate").
#   * Type II: the term is tested in the model without its higher-order
#     relatives (`car::Anova(type = 2)`), the model of the columns of the
#     design that are not theirs (type2_nested_column_masks()). For a term
#     without relatives that model is the fit, and the test is drop1()'s.
#   * Type III, in a model with interactions: the term is tested with its
#     relatives kept, in the design whose unordered factors are coded to
#     sum to zero (.type3_sum_design()). Without interactions both types
#     are the test of the fit.
# The models are refitted on the design matrix itself, from the model
# frame the fit stores: no data are evaluated again. A refit that fails or
# warns leaves the cell of its term empty, with a warning.
.logistf_partial_chi2 <- function(coefs, fit, show_columns, model_id) {
  if (
    !.wants_term_test(show_columns, "partial_chi2") ||
      !inherits(fit, "logistf")
  ) {
    return(coefs)
  }
  tt <- stats::terms(fit$formula)
  labs <- attr(tt, "term.labels")
  if (length(labs) == 0L) {
    return(coefs)
  }
  d <- .logistf_design(fit)
  if (is.null(d)) {
    .warn_ml_model_undefined(
      model_id,
      "the fit was made with `model = FALSE`, which keeps no model frame"
    )
    return(coefs)
  }
  if (isTRUE(d$coding_lost)) {
    .warn_ml_model_undefined(
      model_id,
      .LOGISTF_CODING_LOST,
      .HINT_LOGISTF_CODING
    )
    return(coefs)
  }
  asgn <- attr(d$X, "assign")
  type <- .partial_type_in_force()
  interactions <- any(attr(tt, "order") > 1L)
  firth <- .logistf_is_firth(fit)
  # The reference: the fit refitted on its own design, which must give its
  # penalized log-likelihood back.
  ref <- .logistf_design_fit(fit, d$X, firth)
  ll_fit <- unname(fit$loglik[["full"]])
  if (
    !is.null(ref$reason) ||
      abs(unname(ref$fit$loglik[["full"]]) - ll_fit) >
        1e-6 * max(1, abs(ll_fit))
  ) {
    .warn_ml_model_undefined(
      model_id,
      ref$reason %||% "the refit of its design does not give the fit back"
    )
    return(coefs)
  }
  sum3 <- NULL
  if (identical(type, "III") && interactions) {
    Xs <- .type3_sum_design(tt, d$mf)
    sum3 <- list(
      fit = .logistf_design_fit(fit, Xs, firth),
      asgn = attr(Xs, "assign")
    )
  }
  tests <- list()
  for (k in unique(asgn[asgn != 0L])) {
    res <- if (!is.null(sum3)) {
      if (!is.null(sum3$fit$reason)) {
        sum3$fit
      } else {
        .logistf_term_test(sum3$fit$fit, which(sum3$asgn == k), firth)
      }
    } else {
      masks <- type2_nested_column_masks(tt, asgn, labs[k])
      if (!masks$has_relatives) {
        .logistf_term_test(ref$fit, which(asgn == k), firth)
      } else {
        keep <- masks$keep_with
        with <- .logistf_design_fit(fit, d$X[, keep, drop = FALSE], firth)
        if (!is.null(with$reason)) {
          with
        } else {
          .logistf_term_test(with$fit, which(asgn[keep] == k), firth)
        }
      }
    }
    if (!is.null(res$reason)) {
      .warn_partial_undefined(
        "partial chi-squared",
        labs[k],
        res$reason,
        model_id
      )
      next
    }
    tests[[as.character(k)]] <- res
  }
  rows <- .partial_chi2_rows(
    stats::coef(fit),
    asgn,
    tests,
    labs,
    detect_factor_term_meta(fit)
  )
  if (is.null(rows)) {
    return(coefs)
  }
  .bind_partial_rows(coefs, rows)
}

# A logistf fit on the design matrix `X` (its columns as they are, the
# intercept among them), with the response, weights and offset of `fit`.
# list(fit) or list(reason): an error or a warning of the fit.
.logistf_design_fit <- function(fit, X, firth) {
  mf <- fit$model
  Xd <- unclass(X)
  attr(Xd, "assign") <- NULL
  attr(Xd, "contrasts") <- NULL
  colnames(Xd) <- paste0(".x", seq_len(ncol(Xd)))
  dd <- data.frame(.y = stats::model.response(mf), Xd)
  dd$.w <- stats::model.weights(mf) %||% rep(1, nrow(dd))
  dd$.off <- stats::model.offset(mf) %||% rep(0, nrow(dd))
  f <- stats::as.formula(paste(
    ".y ~ 0 +",
    paste(colnames(Xd), collapse = " + "),
    "+ offset(.off)"
  ))
  environment(f) <- asNamespace("stats")
  # The weights column is named by a symbol built here: R CMD check reads
  # a bare `.w` as an undefined global variable.
  .logistf_quiet(eval(bquote(logistf::logistf(
    f,
    data = dd,
    weights = .(as.name(".w")),
    firth = firth,
    pl = FALSE,
    control = fit$control %||% logistf::logistf.control()
  ))))
}

# logistftest() of the columns `cols` of the design of `obj`: the
# chi-square, its df and p, or list(reason).
.logistf_term_test <- function(obj, cols, firth) {
  if (length(cols) == 0L) {
    return(list(reason = "the term has no column in the design")) # nocov
  }
  lt <- .logistf_quiet(logistf::logistftest(obj, test = cols, firth = firth))
  if (!is.null(lt$reason)) {
    return(lt)
  }
  lt <- lt$fit
  chi2 <- max(0, -2 * unname(lt$loglik[["null"]] - lt$loglik[["full"]]))
  list(
    chi2 = chi2,
    df = lt$df,
    p_value = stats::pchisq(chi2, lt$df, lower.tail = FALSE)
  )
}

# Evaluate `expr`: list(fit) or, on an error or a warning, list(reason).
.logistf_quiet <- function(expr) {
  warned <- NULL
  out <- tryCatch(
    withCallingHandlers(
      expr,
      warning = function(w) {
        warned <<- c(warned, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    ),
    error = function(e) e
  )
  if (inherits(out, "error")) {
    return(list(
      reason = sprintf("its refit failed (%s)", conditionMessage(out))
    ))
  }
  if (length(warned)) {
    return(list(reason = sprintf("its refit warned (%s)", warned[1L])))
  }
  list(fit = out)
}
