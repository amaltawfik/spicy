# ---------------------------------------------------------------------------
# Average marginal effects of a sample-selection fit
# (sampleSelection::selection() and heckit()).
#
# Each equation has the AME of its own quantity:
#   * the selection equation, a probit: the probability of being observed,
#     Phi(z'g), averaged over the rows of the fit;
#   * the outcome equation: the mean of the outcome in the whole population,
#     observed or not, x'b for a continuous outcome and Phi(x'b) for a
#     binary one, averaged over the rows of the fit whose outcome regressors
#     are known (a row not selected may lack them).
# Each quantity depends on the coefficients of its own equation alone, so the
# delta method takes the block of the covariance of the fit for that
# equation, and the AME is that of a generalized linear model with these
# coefficients and this block. .selection_ame_view() builds that model, and
# the AME rows come from the path every class shares
# (.attach_ame_to_frame_coefs()). The default prediction of marginaleffects
# for the class is the probability of selection in both equations: it is not
# used.
# ---------------------------------------------------------------------------

# Why the AME of a selection fit are not computed, NULL when they are. The
# sentence goes to the error or the warning of table_regression().
.selection_ame_refused <- function(fit) {
  if (!identical(as.character(fit$tobitType), "2")) {
    paste0(
      "the AME is computed for a sample-selection model, whose outcome is ",
      "observed on the selected rows only, and not for a treatment-effects ",
      "model."
    )
  } else if (identical(fit$outcomeVar, "interval")) {
    paste0(
      "the AME is computed for a continuous or a binary outcome, and not for ",
      "an outcome observed in intervals (`boundaries`)."
    )
  }
}

# The coefficient rows of a selection fit with the AME of its two equations,
# when the columns ask for one.
.selection_attach_ame <- function(coefs, fit, ci_level, show_columns) {
  if (!any(.AME_COLUMN_TOKENS %in% show_columns)) {
    return(coefs)
  }
  rows <- .selection_ame_rows(fit)
  if (is.character(rows)) {
    .warn_ame_data_check(fit, rows)
    return(coefs)
  }
  blocks <- lapply(names(rows$designs), function(eq) {
    own <- coefs[coefs$outcome_level %in% eq, , drop = FALSE]
    # An equation without a predictor has no AME to compute.
    if (!length(attr(rows$terms[[eq]], "term.labels"))) {
      return(own)
    }
    prefix <- paste0(eq, ": ")
    texts <- c("term", "label")
    own[texts] <- lapply(own[texts], substring, nchar(prefix) + 1L)
    own$outcome_level <- NA_character_
    own <- .attach_ame_to_frame_coefs(
      own,
      .selection_ame_view(fit, eq, rows),
      ci_level,
      show_columns
    )
    own[texts] <- lapply(own[texts], function(x) paste0(prefix, x))
    own$outcome_level <- eq
    own$is_intercept <- own$is_intercept %in% TRUE
    own
  })
  do.call(rbind, blocks)
}

# The rows of a selection fit, for its AME: list(data, terms, frames,
# designs, used, weights), the last four by row of `data` and `used` by
# equation, or the reason no data give the fit back.
#
# The data are those heckit() worked on, kept in its frame, that of the
# second step of a two-step fit or of the start of a fit by maximum
# likelihood, then those of the call, for a fit given `start`.
.selection_ame_rows <- function(fit) {
  trms <- lapply(
    c(selection = "selection", outcome = "outcome"),
    .selection_equation_terms,
    fit = fit
  )
  two <- if (identical(fit$method, "2step")) fit else fit$twoStep
  own <- if (!is.null(two)) environment(two$lm$terms)
  env <- environment(trms$selection)
  sources <- list(
    function() get("data", envir = own, inherits = FALSE),
    function() {
      eval(fit$call$data, env) %||%
        .cluster_data_with(
          trms$selection,
          all.vars(trms$outcome),
          global = TRUE
        )
    }
  )
  why <- "its data are no longer found, and the rows it used cannot be read back."
  for (source in sources) {
    rows <- tryCatch(
      .selection_read_rows(fit, trms, as.data.frame(source()), two$weights),
      error = function(e) NULL
    )
    if (is.null(rows)) {
      next
    }
    if (.selection_rows_are_own(fit, rows, own)) {
      return(rows)
    }
    why <- "the data of the fit are no longer those it was fitted on."
  }
  why
}

# `data` read as selection() reads them (sampleSelection 1.2.16): `subset`
# applied, by maximum likelihood only, then a row dropped when its selection
# response, a selection regressor or its weight is missing, or, for a
# selected row, its outcome or an outcome regressor.
.selection_read_rows <- function(fit, trms, data, weights) {
  env <- environment(trms$selection)
  if (identical(fit$method, "ml") && !is.null(fit$call[["subset"]])) {
    kept <- eval(fit$call[["subset"]], data, env)
    data <- data[if (is.logical(kept)) which(kept) else kept, , drop = FALSE]
  }
  frames <- lapply(
    trms,
    stats::model.frame,
    data = data,
    na.action = stats::na.pass,
    drop.unused.levels = TRUE
  )
  designs <- Map(stats::model.matrix, trms, frames)
  known <- lapply(designs, function(X) rowSums(!is.finite(X)) == 0)
  ys <- stats::model.response(frames$selection)
  ys <- ys == utils::tail(levels(as.factor(ys)), 1L)
  w <- weights %||% eval(fit$call$weights, env) %||% rep(1, nrow(data))
  used <- !is.na(ys) &
    known$selection &
    (!ys |
      (known$outcome & !is.na(stats::model.response(frames$outcome)))) &
    !is.na(w)
  list(
    data = data,
    terms = trms,
    frames = frames,
    designs = designs,
    selected = ys,
    used = list(selection = used, outcome = used & known$outcome),
    weights = w
  )
}

# Whether the rows read are those of the fit: the designs heckit() kept in
# its frame `own`, row by row, those of the rows not selected included.
#
# A fit given `start` has no such frame, and that of a fit with a `subset`
# holds the rows left out. The gradient by observation is read instead: the
# score of a row in the coefficients of an equation is a number times its
# regressors, and for a row not selected that number is known,
# -w phi(z) / Phi(-z).
.selection_rows_are_own <- function(fit, rows, own) {
  near <- function(a, b, tol = 1e-8) {
    identical(is.na(c(a)), is.na(c(b))) &&
      all(abs(a - b) <= tol * (abs(a) + abs(b)), na.rm = TRUE)
  }
  X <- lapply(rows$designs, function(X) {
    unname(X[rows$used$selection, , drop = FALSE])
  })
  if (nrow(X$selection) != fit$param$nObs) {
    return(FALSE)
  }
  index <- fit$param$index
  if (identical(fit$method, "2step") || is.null(fit$call[["subset"]])) {
    if (is.environment(own)) {
      return(near(X$selection, own$XS) && near(X$outcome, own$XO))
    }
  }
  scored <- function(X, G) {
    s <- rowSums(G * X) / rowSums(X^2)
    if (near(G, s * X)) s
  }
  on <- rows$selected[rows$used$selection]
  g <- unname(fit$gradientObs)
  s <- scored(X$selection, g[, index$betaS, drop = FALSE])
  z <- drop(X$selection %*% stats::coef(fit)[index$betaS])
  mills <- exp(
    stats::dnorm(z, log = TRUE) - stats::pnorm(-z, log.p = TRUE)
  )
  !is.null(s) &&
    near(s[!on], -(rows$weights[rows$used$selection] * mills)[!on], 1e-6) &&
    !is.null(scored(
      X$outcome[on, , drop = FALSE],
      g[on, index$betaO, drop = FALSE]
    ))
}

# One equation of a selection fit as the generalized linear model of its
# AME: a probit for the selection and for a binary outcome, a linear model
# for a continuous one, with the coefficients of the equation. Its class
# gives it the covariance of the fit (vcov() below).
.selection_ame_view <- function(fit, eq, rows) {
  at <- fit$param$index[[c(selection = "betaS", outcome = "betaO")[[eq]]]]
  on <- rows$used[[eq]]
  X <- rows$designs[[eq]][on, , drop = FALSE]
  trm <- rows$terms[[eq]]
  mf <- rows$frames[[eq]][on, , drop = FALSE]
  attr(mf, "terms") <- trm
  b <- stats::setNames(unname(stats::coef(fit)[at]), colnames(X))
  V <- unname(stats::vcov(fit)[at, at, drop = FALSE])
  dimnames(V) <- list(names(b), names(b))
  probit <- eq == "selection" || identical(fit$outcomeVar, "binary")
  family <- if (probit) stats::binomial("probit") else stats::gaussian()
  eta <- drop(X %*% b)
  data <- rows$data[on, , drop = FALSE]
  view <- structure(
    list(
      coefficients = b,
      linear.predictors = eta,
      fitted.values = family$linkinv(eta),
      rank = length(b),
      qr = structure(list(pivot = seq_along(b)), class = "qr"),
      family = family,
      prior.weights = rows$weights[on],
      df.residual = .selection_df(fit),
      call = as.call(list(
        quote(stats::glm),
        formula = stats::formula(trm),
        data = fit$call$data
      )),
      formula = stats::formula(trm),
      terms = trm,
      model = mf,
      xlevels = stats::.getXlevels(trm, mf),
      contrasts = attr(rows$designs[[eq]], "contrasts"),
      vcov = V
    ),
    class = c("spicy_selection_equation", "glm", "lm")
  )
  # A term that reads the other rows (`x - mean(x)`) is held at what
  # selection() read on every row of the data, those it then dropped
  # included.
  view <- .freeze_terms(view, rows$data)$fit
  if (utils::packageVersion("marginaleffects") >= "1.0.0") {
    view <- marginaleffects::set_modeldata(view, data)
  }
  view
}

#' @exportS3Method stats::vcov
#' @noRd
vcov.spicy_selection_equation <- function(object, ...) {
  object$vcov
}
