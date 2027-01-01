# The variance of a fit: one matrix, read here by the classical standard
# errors, the bread of a sandwich, the AME, the Wald tests, the cut-points and
# the pooling over imputed data sets.
#
# It is vcov(fit), but for a glmmTMB fit, whose parameters vcov() can name in
# the wrong order (.glmmTMB_vcov()), and for the classes whose vcov() depends
# on the units of the predictors. For an income in francs, the estimates were
# right and the standard errors were not, without a word: at a mean of 3000
# and a standard deviation of 1000, a third of the right one for a multinom
# and half of it for a polr (2026-12-30, nnet 7.3-21, MASS 7.3-66). Two causes:
#   * the inverse. The information on a coefficient grows with the square of the
#     unit of its predictor. nnet, MASS and survey take a pseudo-inverse, which
#     sets to 0 the singular values under 1.5e-8 times the largest, those of
#     the other coefficients; so does mclogit where solve() stops, beside an
#     income in francs and its square. flexsurv raises the small eigenvalues of
#     the variance to 1e-8 times the largest, and maxLik gives infinite
#     variances when the eigenvalues span more than 1e12.
#   * the information. optim() differentiates the gradient with steps of 1e-3 on
#     the coefficients, whatever the predictor: over an income of 3000, such a
#     step moves the linear predictor by 3.
# The score of a fit, the gradient of its log-likelihood at the estimates, is
# beside its information: it says how far from the maximum the fit stopped
# (.off_maximum()).

# The variance of `fit`, the user's or a refit. A fit completed by .whole_fit()
# carries that of the fit it completes.
.fit_vcov <- function(fit) {
  if (!is.null(attr(fit, "spicy_vcov"))) {
    attr(fit, "spicy_vcov")
  } else if (inherits(fit, "merMod")) {
    .merMod_vcov(fit)
  } else if (inherits(fit, "glmmTMB")) {
    .glmmTMB_vcov(fit)
  } else if (inherits(fit, "polr") && !inherits(fit, "stanreg")) {
    .polr_vcov(fit)
  } else if (inherits(fit, "svyolr")) {
    .svyolr_vcov(fit)
  } else if (inherits(fit, "clmm")) {
    .clmm_vcov(fit)
  } else if (inherits(fit, "multinom")) {
    .multinom_vcov(fit)
  } else if (inherits(fit, "mblogit")) {
    .inverse_information(fit$information.matrix)
  } else if (inherits(fit, c("zeroinfl", "hurdle"))) {
    .pscl_vcov(fit)
  } else if (inherits(fit, "flexsurvreg")) {
    .flexsurv_vcov(fit)
  } else if (inherits(fit, "selection")) {
    .selection_vcov(fit)
  } else {
    stats::vcov(fit)
  }
}

# The score of `fit`, the gradient of its log-likelihood at the estimates, in the
# order of its variance, for the classes whose optimizer can stop off the
# maximum and say that it converged; NULL for the others. An error when it
# cannot be computed on the data of the fit.
.fit_score <- function(fit) {
  if (.betareg_is_extended(fit)) {
    .rowwise_score(.betareg_rows(fit), fit$loglik)
  } else if (inherits(fit, "polr") && !inherits(fit, "stanreg")) {
    .polr_derivatives(fit)$score
  } else if (inherits(fit, "svyolr")) {
    .svyolr_score(fit)
  } else if (inherits(fit, "multinom")) {
    .multinom_score(fit)
  } else if (inherits(fit, "mlogit")) {
    colSums(fit$gradient)[!(attr(fit$coefficients, "fixed") %||% FALSE)]
  } else if (inherits(fit, c("zeroinfl", "hurdle"))) {
    .rowwise_score(.pscl_rows(fit), fit$loglik)
  } else if (inherits(fit, "flexsurvreg")) {
    free <- names(fit$coefficients)[fit$optpars]
    .rowwise_score(.flexsurv_rows(fit), fit$loglik)[free]
  }
}

# The classes .fit_vcov() does not take from vcov(), for the functions of
# other packages, which would call it.
.OWN_VCOV_CLASSES <- c("polr", "multinom", "mblogit", "zeroinfl", "hurdle")

# The inverse of the information `H`, NA when it is singular. It is put at unit
# diagonal first, where the units of the predictors leave the condition and the
# signs of the eigenvalues alone: the correlation of the coefficients makes
# them. The tolerance is that of lm() on a design (1e-7), squared.
.inverse_information <- function(H) {
  s <- .unit_diagonal(H)
  V <- tryCatch(s * solve(s * H, tol = 1e-14), error = function(e) NA_real_ * H)
  (V + t(V)) / 2
}

# What multiplies the matrix `H` to put it at unit diagonal.
.unit_diagonal <- function(H) tcrossprod(1 / sqrt(abs(diag(H))))

# A model whose rows have a log-likelihood that depends on the coefficients
# through linear predictors is a list, `rows`: its `parts`, each with the design
# `x` and the linear predictor `at` of one of them, `loglik`, the function that
# gives the log-likelihood of the rows for a list of linear predictors, and the
# weights `w`. It is differentiated in the linear predictors, by steps that are
# small whatever the units of the data (.rows_steps()), and the designs carry the
# result to the coefficients. An error when the log-likelihood is not `fitted`,
# that of the fit.
.rowwise_score <- function(rows, fitted) {
  colSums(.rowwise_scores(rows, fitted))
}

# The scores of the rows, a column for each coefficient.
.rowwise_scores <- function(rows, fitted) {
  at <- .rows_at(rows, fitted)
  h <- .rows_steps(rows, at)
  do.call(
    cbind,
    lapply(names(at), function(i) {
      rows$w * .rows_slope(rows, at, i, h[[i]]) * rows$parts[[i]]$x
    })
  )
}

.rowwise_information <- function(rows, fitted) {
  parts <- rows$parts
  at <- .rows_at(rows, fitted)
  h <- .rows_steps(rows, at)
  moved <- function(i, a, j, b) {
    at[[i]] <- at[[i]] + a
    at[[j]] <- at[[j]] + b
    rows$loglik(at)
  }
  k <- names(parts)
  block <- function(i, j) {
    a <- h[[i]]
    b <- h[[j]]
    d <- moved(i, a, j, b) -
      moved(i, a, j, -b) -
      moved(i, -a, j, b) +
      moved(i, -a, j, -b)
    -crossprod(parts[[i]]$x, rows$w * d / (4 * a * b) * parts[[j]]$x)
  }
  do.call(
    rbind,
    lapply(k, function(i) {
      do.call(cbind, lapply(k, function(j) block(i, j)))
    })
  )
}

.rows_at <- function(rows, fitted) {
  at <- lapply(rows$parts, `[[`, "at")
  .check_criterion(sum(rows$w * rows$loglik(at)), fitted)
  at
}

# The slope of the log-likelihood of each row along the linear predictor `i`,
# over a step `h` on both sides.
.rows_slope <- function(rows, at, i, h) {
  up <- down <- at
  up[[i]] <- up[[i]] + h
  down[[i]] <- down[[i]] - h
  (rows$loglik(up) - rows$loglik(down)) / (2 * h)
}

# The step along each linear predictor: 1e-3, or less where the log-likelihood of
# a row changes by more than the step, in root mean square. The shape of a
# Gompertz multiplies the time: in days, a step of 1e-3 is a long one.
.rows_steps <- function(rows, at) {
  slope <- vapply(
    names(at),
    function(i) sqrt(mean(.rows_slope(rows, at, i, 1e-6)^2)),
    numeric(1)
  )
  1e-3 / pmax(slope, 1)
}

# An error unless `at`, the deviance or the log-likelihood computed at the
# estimates on the model frame of a fit, is the one the fit kept (`fitted`): the
# same function at the same point. A relative gap over 1e-8 says that the frame
# is no longer the data of the fit.
.check_criterion <- function(at, fitted) {
  if (!isTRUE(abs(at - fitted) <= 1e-8 * max(1, abs(fitted)))) {
    stop("The likelihood at the estimates is not that of the fit.")
  }
}

# `H`, an information computed on the model frame of `fit`, or the reason why
# it cannot be.
.on_model_frame <- function(fit, H) {
  tryCatch(H, error = function(e) {
    spicy_abort(
      c(
        sprintf(
          "The variance of this `%s` fit cannot be computed on its model frame.",
          class(fit)[1L]
        ),
        "x" = conditionMessage(e),
        "i" = "Refit the model."
      ),
      class = "spicy_unsupported"
    )
  })
}

# ---- clmm --------------------------------------------------------------------

# ordinal stops where the Hessian of the fit is not positive definite. With a
# group variance of 0, the Hessian is 0 for that parameter, and rounding gives
# it its sign. The variance is NA there, that of a singular information.
.clmm_vcov <- function(fit) {
  if (is.null(fit$Hessian)) {
    spicy_abort(
      c(
        "The standard errors of a `clmm` fit are in its Hessian, which this one does not have.",
        "i" = "Refit the model with `Hess = TRUE`, the default."
      ),
      class = "spicy_unsupported"
    )
  }
  tryCatch(
    stats::vcov(fit),
    error = function(e) {
      V <- fit$Hessian
      V[] <- NA_real_
      V
    }
  )
}

# ---- multinom ----------------------------------------------------------------

# nnet keeps the coefficients of aliased columns, those of the smallest norm,
# whose variance is the pseudo-inverse of the information. Its Hessian takes a
# censored row for a complete one: what the row leaves out is the same sum over
# the probabilities of its candidate categories.
.multinom_vcov <- function(fit) {
  H <- if (isTRUE(fit[["censored"]])) {
    .multinom_information(fit) -
      .multinom_information(fit, .multinom_shares(fit))
  } else {
    fit[["Hessian"]] %||% .multinom_information(fit)
  }
  V <- .inverse_information(H)
  if (anyNA(V)) .pseudo_inverse(H) else V
}

# The coefficients of a multinom, in the order and under the names of its
# vcov(): those of each category but the first, one category after the other.
.multinom_coef_vector <- function(fit) {
  b <- stats::coef(fit)
  if (!is.matrix(b)) {
    return(b)
  }
  nm <- paste(rep(rownames(b), each = ncol(b)), colnames(b), sep = ":")
  stats::setNames(as.vector(t(b)), nm)
}

# The pseudo-inverse of a singular information, its rank read at unit diagonal:
# there it is E L E', so that H is B L B'. The column of an empty cell leaves a
# 0 on the diagonal.
.pseudo_inverse <- function(H) {
  s <- sqrt(diag(H))
  s[s == 0] <- 1
  e <- eigen(H / tcrossprod(s), symmetric = TRUE)
  on <- e$values > 1e-14 * e$values[1L]
  B <- s * e$vectors[, on, drop = FALSE]
  B <- qr.coef(qr(B, LAPACK = TRUE), diag(nrow(H)))
  V <- crossprod(B, B / e$values[on])
  # A column of zeros in the design gives sums of exact zeros in H, on every
  # platform, and a row and a column of zeros in its pseudo-inverse, where the
  # rounding leaves 1e-30. A tolerance would take in a predictor of order 1e9.
  none <- rowSums(H != 0) == 0
  V[none, ] <- 0
  V[, none] <- 0
  dimnames(V) <- dimnames(H)
  V
}

# The information of a multinom, in the order of .multinom_coef_vector(). It
# is that of nnet, whose sum over the rows is written in R.
.multinom_information <- function(fit, P = as.matrix(fit$fitted.values)) {
  X <- stats::model.matrix(fit)
  if (is.matrix(stats::coef(fit))) {
    P <- P[, -1L, drop = FALSE]
  }
  nm <- names(.multinom_coef_vector(fit))
  w <- as.vector(fit$weights)
  k <- seq_len(ncol(P))
  PX <- do.call(cbind, lapply(k, function(j) P[, j] * X))
  H <- -crossprod(PX, w * PX)
  for (j in k) {
    at <- (j - 1L) * ncol(X) + seq_len(ncol(X))
    H[at, at] <- H[at, at] + crossprod(X, w * PX[, at, drop = FALSE])
  }
  dimnames(H) <- list(nm, nm)
  H
}

# The share of each category in the rows of a multinom, the response. A
# censored row has candidate categories: their probabilities given that the
# category is one of them take the place of the shares.
.multinom_shares <- function(fit) {
  P <- as.matrix(fit$fitted.values)
  y <- P + fit$residuals
  if (isTRUE(fit[["censored"]])) {
    y <- y * P / rowSums(y * P)
  }
  y
}

# The gradient at the estimates of what nnet maximizes, in the order of
# .multinom_coef_vector(): the log-likelihood, less `decay` times the squared
# coefficients. An error when the data of the call are no longer those of the
# fit.
.multinom_score <- function(fit) {
  if (identical(c(.multinom_design_state(fit)), "changed")) {
    stop("The data are not those of the fit.")
  }
  X <- stats::model.matrix(
    fit$terms,
    stats::model.frame(fit),
    contrasts.arg = fit$contrasts
  )
  P <- as.matrix(fit$fitted.values)
  r <- as.vector(fit$weights) * (.multinom_shares(fit) - P)
  if (is.matrix(stats::coef(fit))) {
    r <- r[, -1L, drop = FALSE]
  }
  fit$wts <- fit[["decay"]] * fit$wts
  as.vector(crossprod(X, r)) - 2 * .multinom_coef_vector(fit)
}

# ---- polr and svyolr ---------------------------------------------------------

# The variance of a polr, its coefficients then its cut-points. MASS computes a
# Hessian on request only (`Hess = TRUE`): vcov() of another fit refits it on
# the data named in the call, read again where vcov() is called. This one is
# computed for every fit, on the model frame it keeps.
.polr_vcov <- function(fit) {
  .inverse_information(
    .on_model_frame(fit, .polr_derivatives(fit)$information)
  )
}

# polr() holds the cut-points minus the linear predictor within 100.
.polr_derivatives <- function(fit) {
  .cumulative_derivatives(
    fit,
    .polr_design(fit),
    .polr_link_short(fit$method),
    outer = Inf,
    bound = 100,
    fit$deviance
  )
}

.polr_design <- function(fit) {
  mf <- .cumulative_frame(fit)
  .cumulative_design(fit, mf, stats::model.weights(mf) %||% 1)
}

# The model frame of a polr or a clmm, and that of a svyolr, which keeps none.
.cumulative_frame <- function(fit) {
  if (!inherits(fit, "svyolr")) {
    return(stats::model.frame(fit))
  }
  # The coding of a factor is in fit$contrasts: model.frame() drops the one
  # set on the factor itself, and says so.
  .without_contrasts_dropped(stats::model.frame(
    fit$terms,
    .design_ame_data(fit),
    xlev = fit$xlevels
  ))
}

# The variance of a svyolr is a sandwich, D M D with D the inverse of the
# information, computed as MASS does (`Hessian` is the inverse of D), and M the
# variance of the sum of the scores under the design. D is taken from the
# information, M is that of the fit. On replicate weights there is no D: the
# variance is that of the estimates over the replicates.
.svyolr_vcov <- function(fit) {
  V <- stats::vcov(fit)
  if (inherits(fit$survey.design, "svyrep.design")) {
    return(V)
  }
  D <- .inverse_information(
    .on_model_frame(fit, .svyolr_derivatives(fit)$information)
  )
  A <- D %*% fit$Hessian
  A %*% V %*% t(A)
}

# On replicate weights, survey (4.5) estimates the replicates of every fit by
# MASS::polr() with a logit link, and takes a column `w` of the data for their
# weights. The variance is then that of another model: it is taken here over the
# same replicates of the model of the fit, once, where the fit enters a table
# (.fit_as_omit()). Neither variance is had without the design: refused.
.svyolr_own_replicates <- function(fit) {
  if (inherits(fit, "svyolr") && is.null(.design_rows(fit))) {
    spicy_abort(
      c(
        "The variance of a `svyolr` fit needs its survey design, which this one no longer holds.",
        "i" = "Refit the model on its design."
      ),
      class = "spicy_unsupported"
    )
  }
  design <- if (inherits(fit, "svyolr")) fit$survey.design
  if (
    !inherits(design, "svyrep.design") ||
      (identical(fit$method, "logistic") && !"w" %in% names(design$variables))
  ) {
    return(fit)
  }
  at <- .on_model_frame(fit, .svyolr_design(fit))
  start <- c(fit$coefficients, fit$zeta)
  estimates <- function(w, data) {
    replicate <- MASS::polr(
      at$y ~ at$X + offset(at$offset),
      weights = w[at$rows],
      start = start,
      model = FALSE,
      method = fit$method
    )
    c(replicate$coefficients, replicate$zeta)
  }
  V <- .on_model_frame(fit, survey::withReplicates(design, estimates))
  fit$var[] <- stats::vcov(V)[]
  fit
}

# What a svyolr read (.cumulative_design()), and the `rows` of its design it
# used: those without a missing value.
.svyolr_design <- function(fit) {
  design <- fit$survey.design
  data <- .design_ame_data(fit)
  rows <- match(rownames(data), rownames(design$variables))
  w <- unname(.design_weights(design))[rows]
  at <- .cumulative_design(fit, .cumulative_frame(fit), w)
  at$offset <- rep_len(at$offset, length(rows))
  c(at, list(rows = rows))
}

# survey puts the outer cut-points at -100 and 100, and leaves a fit on
# replicate weights to MASS::polr().
.svyolr_derivatives <- function(fit) {
  replicates <- inherits(fit$survey.design, "svyrep.design")
  w <- .design_weights(fit$survey.design)
  .cumulative_derivatives(
    fit,
    .svyolr_design(fit),
    .svyolr_fitted_link(fit),
    outer = if (replicates) Inf else 100,
    bound = if (replicates) 100 else Inf,
    fit$deviance * mean(if (replicates) w else w[w != 0])
  )
}

# The score g of a svyolr leads to the maximum by the step D g, which is not
# V g: V^-1 D g takes the place of g.
.svyolr_score <- function(fit) {
  at <- .svyolr_derivatives(fit)
  step <- .inverse_information(at$information) %*% at$score
  drop(.inverse_information(.svyolr_vcov(fit)) %*% step)
}

# What the fit read in its model frame `mf`: the design without its intercept
# and the columns dropped as aliased, the response, the weights `w` and the
# offset.
.cumulative_design <- function(fit, mf, w) {
  X <- stats::model.matrix(fit$terms, mf, fit$contrasts)
  list(
    X = X[, names(fit$coefficients), drop = FALSE],
    y = stats::model.response(mf),
    w = w,
    offset = stats::model.offset(mf) %||% 0
  )
}

# The slopes of a polr, a svyolr or a clmm, NA for those dropped as aliased,
# which its coefficients leave out: the rows lm() and clm() give them. lm()
# and clm() have no column for a level without observation: its own comes
# with `unused` alone.
.cumulative_slopes <- function(fit, unused = FALSE) {
  b <- if (inherits(fit, "clmm")) fit$beta else fit$coefficients
  columns <- function(mf) {
    X <- stats::model.matrix(
      fit$terms,
      mf[1L, , drop = FALSE],
      if (inherits(fit, "clmm")) .clmm_contrasts(fit) else fit$contrasts
    )
    setdiff(colnames(X), "(Intercept)")
  }
  as_levels <- function(mf, is_class, f) {
    on <- vapply(mf, is_class, NA)
    mf[on] <- lapply(mf[on], f)
    mf
  }
  nm <- tryCatch(
    {
      mf <- as_levels(.cumulative_frame(fit), is.character, factor)
      nm <- columns(mf)
      if (!unused && length(nm) > length(b)) {
        # droplevels() keeps a level NA, which factor() leaves out.
        used <- columns(as_levels(mf, is.factor, droplevels))
        nm <- intersect(nm, c(names(b), used))
      }
      # Read otherwise than by the fit, the frame names other columns.
      if (all(names(b) %in% nm)) nm else names(b)
    },
    error = function(e) names(b)
  )
  stats::setNames(b[nm], nm)
}

# The contrasts of a clmm. With the columns it drops as aliased, clmm()
# loses them: they are those of its call.
.clmm_contrasts <- function(fit) {
  fit$contrasts %||% eval(fit$call$contrasts, environment(fit$terms))
}

# The classes whose predict() multiplies the design of the terms by the
# coefficients: on a coefficient dropped as aliased, it stops or gives NA. The
# AME is taken on the fit with 0 for the dropped ones, and 0 for their
# variance, in `V` that of the others. So is that of a svyolr
# (.design_ame_inputs()).
.WHOLE_CLASSES <- c("polr", "glmrob", "plm", "mmrm")

.whole_fit <- function(fit) {
  b <- .whole_coefs(fit)
  if (!anyNA(b)) {
    return(fit)
  }
  # Not read again: the information on all the columns has no inverse.
  attr(fit, "spicy_vcov") <- .whole_vcov(TRUE, fit)
  if (inherits(fit, "plm")) {
    # Read with the coefficients, for the fixed effects of a within model.
    fit$vcov <- attr(fit, "spicy_vcov")
  }
  b[is.na(b)] <- 0
  if (inherits(fit, "mmrm")) {
    fit$beta_est <- b
    fit$tmb_data$x_cols_aliased[] <- FALSE
  } else {
    fit$coefficients <- b
  }
  fit
}

# `V`: a matrix, or TRUE for the variance of the fit.
.whole_vcov <- function(V, fit) {
  b <- .whole_coefs(fit)
  if (is.null(V) || !anyNA(b)) {
    return(V)
  }
  if (isTRUE(V)) {
    V <- .fit_vcov(fit)
  }
  nm <- names(c(b, fit$zeta))
  kept <- setdiff(nm, names(b)[is.na(b)])
  out <- matrix(0, length(nm), length(nm), dimnames = list(nm, nm))
  out[kept, kept] <- V[kept, kept]
  out
}

# The coefficients of such a fit, NA for the dropped ones, in the order of its
# design.
.whole_coefs <- function(fit) {
  if (inherits(fit, c("polr", "svyolr"))) {
    return(.cumulative_slopes(fit, unused = TRUE))
  }
  b <- stats::coef(fit)
  if (inherits(fit, "plm")) {
    gone <- names(.plm_dropped_terms(fit))
    if (length(gone) > 0L) {
      nm <- colnames(stats::model.matrix(fit, model = "pooling"))
      b <- b[match(nm, names(b))]
      names(b) <- nm
      b <- b[nm %in% c(names(stats::coef(fit)), gone)]
    }
  }
  b
}

# The score and the observed information of a cumulative-link model at its
# estimates, its coefficients then its cut-points. A row of category y has the
# probability p = F(hi) - F(lo), hi and lo its cut-points minus eta, of
# gradients h = (-x, e_y) and l = (-x, e_(y-1)). With f the density, its score
# is s = (f(hi) h - f(lo) l) / p, and its information
# s s' - (f'(hi) h h' - f'(lo) l l') / p.
#
# The outer cut-points are at -`outer` and `outer`, and hi and lo are held
# within `bound`, as the function that fitted the model has them. The cauchit
# link alone leaves a probability beyond 100 (0.003): the estimates are those
# of that likelihood.
.cumulative_derivatives <- function(fit, at, link, outer, bound, deviance) {
  y <- as.integer(at$y)
  w <- at$w
  eta <- drop(at$X %*% fit$coefficients) + at$offset
  cut <- c(-outer, fit$zeta, outer)
  link <- .CUMULATIVE_LINKS[[link]]
  end <- function(k) {
    u <- cut[k] - eta
    held <- pmin(pmax(u, -bound), bound)
    list(
      F = link$p(held),
      f = (u == held) * link$d(held),
      g = (u == held) * link$g(held),
      grad = cbind(-at$X, outer(k - 1L, seq_along(fit$zeta), `==`))
    )
  }
  hi <- end(y + 1L)
  lo <- end(y)
  p <- hi$F - lo$F
  .check_criterion(-2 * sum(w * log(p)), deviance)
  s <- (hi$f * hi$grad - lo$f * lo$grad) / p
  H <- crossprod(s, w * s) -
    crossprod(hi$grad, w * hi$g / p * hi$grad) +
    crossprod(lo$grad, w * lo$g / p * lo$grad)
  nm <- c(names(fit$coefficients), names(fit$zeta))
  dimnames(H) <- list(nm, nm)
  list(score = colSums(w * s), information = H)
}

# ---- zeroinfl and hurdle -----------------------------------------------------

# The variance of a pscl fit, its count coefficients then its zero ones. The
# log of theta is taken out once the information is inverted, as pscl does,
# unless `theta` asks for it.
.pscl_vcov <- function(fit, theta = FALSE) {
  V <- .inverse_information(.on_model_frame(fit, {
    .rowwise_information(.pscl_rows(fit), fit$loglik)
  }))
  if (theta) {
    return(V)
  }
  nm <- names(stats::coef(fit))
  V <- V[seq_along(nm), seq_along(nm), drop = FALSE]
  dimnames(V) <- list(nm, nm)
  V
}

# The rows of a zeroinfl or hurdle fit (.rowwise_score()): two linear predictors,
# that of the counts and that of the zeros, then the log of theta.
.pscl_rows <- function(fit) {
  hurdle <- inherits(fit, "hurdle")
  dist <- if (hurdle) fit$dist else list(count = fit$dist, zero = "binomial")
  y <- stats::model.response(fit$model)
  w <- fit$weights %||% rep(1, length(y))
  on <- w > 0
  y <- y[on]
  parts <- lapply(c(count = "count", zero = "zero"), function(k) {
    x <- stats::model.matrix(fit, model = k)
    eta <- drop(x %*% fit$coefficients[[k]]) + (fit$offset[[k]] %||% 0)
    list(x = x[on, , drop = FALSE], at = eta[on])
  })
  for (k in names(dist)[unlist(dist) == "negbin"]) {
    parts[[paste0("theta_", k)]] <- list(
      x = matrix(1, length(y), 1L),
      at = rep(log(if (hurdle) fit$theta[[k]] else fit$theta), length(y))
    )
  }
  # log P(Y = n) under the count distribution of the part `k`.
  log_p <- function(n, at, k) {
    mu <- exp(at[[k]])
    if (dist[[k]] == "poisson") {
      return(stats::dpois(n, mu, log = TRUE))
    }
    size <- if (dist[[k]] == "negbin") exp(at[[paste0("theta_", k)]]) else 1
    stats::dnbinom(n, size = size, mu = mu, log = TRUE)
  }
  loglik <- function(at) {
    none <- log_p(0, at, "count")
    if (!hurdle) {
      p <- fit$linkinv(at$zero)
      return(ifelse(
        y == 0,
        log(p + (1 - p) * exp(none)),
        log(1 - p) + log_p(y, at, "count")
      ))
    }
    zero <- if (dist$zero == "binomial") {
      log(1 - fit$linkinv(at$zero))
    } else {
      log_p(0, at, "zero")
    }
    ifelse(
      y == 0,
      zero,
      log(-expm1(zero)) + log_p(y, at, "count") - log(-expm1(none))
    )
  }
  list(parts = parts, loglik = loglik, w = w[on])
}

# ---- flexsurvreg -------------------------------------------------------------

# The variance of the parameters flexsurv estimated (`fixedpars` leaves the
# others): those of the distribution, on the scale of their linear predictor,
# then the coefficients.
.flexsurv_vcov <- function(fit) {
  free <- names(fit$coefficients)[fit$optpars]
  .inverse_information(.on_model_frame(fit, .flexsurv_information(fit, free)))
}

# flexsurv writes the second derivatives of the exponential, the Weibull, the
# Gompertz and the splines, for data censored on the right only: the
# information of the fit is then exact. It leaves the others to optim().
.flexsurv_information <- function(fit, free) {
  m <- fit$data$m
  y <- fit$data$Y
  if (
    isTRUE(fit$dfns$hessian) &&
      !any(is.finite(c(m[["(rtrunc)"]], y[y[, "status"] != 1, "time2"])))
  ) {
    H <- fit$opt$hessian
    dimnames(H) <- list(free, free)
    return(H)
  }
  .rowwise_information(.flexsurv_rows(fit), fit$loglik)[
    free,
    free,
    drop = FALSE
  ]
}

# The rows of a flexsurvreg fit (.rowwise_score()): each parameter of the
# distribution has a linear predictor, the variable `eta_*` of the model below.
.flexsurv_rows <- function(fit) {
  m <- fit$data$m
  pars <- fit$dlist$pars
  b <- fit$coefficients
  eta <- stats::setNames(paste0("eta_", pars), pars)
  parts <- lapply(stats::setNames(pars, eta), function(p) {
    x <- fit$data$mml[[p]] %||% matrix(1, nrow(m), 1L)
    colnames(x) <- c(p, names(b)[length(pars) + fit$mx[[p]]])
    list(x = x, at = drop(x %*% b[colnames(x)]))
  })
  # flexsurvreg() itself gives the log-likelihood of the rows, at fixed
  # parameters: each is 0 plus its linear predictor, of coefficient 1.
  loc <- fit$dlist$location
  zero <- vapply(fit$dlist$inv.transforms, function(f) f(0), numeric(1))
  bhazard <- rep_len(m[["(bhazard)"]] %||% 0, nrow(m))
  rtrunc <- rep_len(m[["(rtrunc)"]] %||% Inf, nrow(m))
  anc <- lapply(eta[setdiff(pars, loc)], stats::reformulate)
  loglik <- function(at) {
    d <- data.frame(at, bhazard, rtrunc)
    d$time <- m[[1L]]
    flexsurv::flexsurvreg(
      stats::reformulate(eta[[loc]], "time"),
      anc = if (length(anc)) anc,
      data = d,
      dist = fit$dlist,
      dfns = fit$dfns,
      aux = fit$aux,
      inits = c(zero, rep(1, length(pars))),
      fixedpars = TRUE,
      bhazard = bhazard,
      rtrunc = rtrunc
    )$logliki
  }
  w <- m[["(weights)"]] %||% rep(1, nrow(m))
  list(parts = parts, loglik = loglik, w = w)
}

# ---- betareg -----------------------------------------------------------------

# betareg writes the information of a beta regression. It leaves to optim() that
# of an extended-support fit, and of any other under `hessian = TRUE`: finite
# differences by steps of 1e-3 in the coefficients, whatever their predictors.
# There is no standard error where a search stopped on an information that is
# not positive definite: the variance is NA. A fit whose coefficients are not
# found is refused with its frame.
.betareg_with_hessian <- function(fit) {
  if (
    !isTRUE(fit$control$hessian) ||
      fit$type != "ML" ||
      is.null(.betareg_part(fit, "coefficients", "mean"))
  ) {
    return(fit)
  }
  V <- .on_model_frame(fit, .betareg_inverse(fit))
  fit$vcov[] <- if (.is_definite(V)) V else NA_real_
  fit
}

.betareg_inverse <- function(fit) {
  .inverse_information(.rowwise_information(.betareg_rows(fit), fit$loglik))
}

# Whether the symmetric matrix `V` is positive definite.
.is_definite <- function(V) {
  !anyNA(V) &&
    all(eigen(V * .unit_diagonal(V), TRUE, only.values = TRUE)$values > 0)
}

# The rows of a betareg fit (.rowwise_score()): the linear predictors of the
# mean and of the precision, then the log of nu when betareg estimated it.
.betareg_rows <- function(fit) {
  y <- fit[["y"]] %||% stats::model.response(stats::model.frame(fit))
  linear <- function(part) {
    x <- stats::model.matrix(fit, model = part)
    offset <- .betareg_part(fit, "offset", part) %||% 0
    list(
      x = x,
      at = drop(x %*% .betareg_part(fit, "coefficients", part)) + offset
    )
  }
  parts <- list(mean = linear("mean"), precision = linear("precision"))
  if (!is.null(.betareg_part(fit, "coefficients", "nu"))) {
    parts$nu <- list(
      x = matrix(1, length(y), 1L),
      at = rep(log(fit$nu), length(y))
    )
  }
  mean_link <- .betareg_part(fit, "link", "mean")
  link <- .betareg_part(fit, "link", "precision")
  # A step along the precision is relative to it: a constant one is its own
  # linear predictor, in the hundreds when the outcomes are close to their mean.
  eta <- parts$precision$at
  unit <- mean(link$linkinv(eta) / link$mu.eta(eta))
  parts$precision <- lapply(parts$precision, `/`, unit)
  loglik <- function(at) {
    law <- list(
      y,
      mu = mean_link$linkinv(at$mean),
      phi = link$linkinv(at$precision * unit),
      log = TRUE
    )
    nu <- if (is.null(at$nu)) fit[["nu"]] else exp(at$nu)
    switch(
      fit$dist %||% "beta",
      beta = do.call(betareg::dbetar, law),
      xbeta = do.call(betareg::dxbeta, c(law, list(nu = nu))),
      xbetax = do.call(
        betareg::dxbetax,
        c(law, list(nu = nu, quad = fit$control$quad))
      )
    )
  }
  list(parts = parts, loglik = loglik, w = fit$weights %||% rep(1, length(y)))
}

# ---- selection ---------------------------------------------------------------

# sampleSelection writes the information of a fit by maximum likelihood, and
# that of the probit of a fit in two steps; maxLik inverts them.
.selection_vcov <- function(fit) {
  V <- stats::vcov(fit)
  if (identical(fit$method, "ml")) {
    on <- which(!fit$fixed)
    V[on, on] <- .inverse_information(-fit$hessian[on, on, drop = FALSE])
    # An outcome observed in intervals: the fit is on log(sigma) and
    # atanh(rho), whose variance is carried to sigma, sigma^2 and rho.
    if (!is.null(fit$vcovAll)) {
      at <- seq_along(fit$fixed)
      b <- fit$coefAll
      J <- diag(length(b))[, at]
      dimnames(J) <- dimnames(V[, at])
      J["sigma", "logSigma"] <- b[["sigma"]]
      J["sigmaSq", "logSigma"] <- 2 * b[["sigmaSq"]]
      J["rho", "atanhRho"] <- 1 - b[["rho"]]^2
      V[] <- J %*% V[at, at] %*% t(J)
    }
    return(V)
  }
  at <- fit$param$index
  probit <- .inverse_information(-fit$probit$hessian)
  V[at$betaS, at$betaS] <- probit
  # The second step carries the variance of the probit; a treatment-effects
  # fit in two steps has none for its outcome.
  if (identical(as.character(fit$tobitType), "2")) {
    # The selection indicator is in the frame of the fitting function.
    on <- get("YS", environment(fit$lm$terms), inherits = FALSE) == 1
    V[at$outcome, at$outcome] <- sampleSelection::heckitVcov(
      stats::model.matrix(fit$lm),
      stats::model.matrix(fit$probit)[on, , drop = FALSE],
      probit,
      fit$rho,
      fit$imrDelta[on],
      fit$sigma
    )
  }
  V
}

# ---- glmmTMB and glmer -------------------------------------------------------

# A fit by glmmTMB() or glmer() keeps the second derivatives of its criterion
# at the estimates, where its own functions read them (vcov(), summary(),
# confint(), sandwich()), and through them those of other packages. They are
# numerical, with steps of 1e-3 (glmmTMB) and 1e-4 (lme4) on each coefficient
# whatever its predictor. In models with a random intercept (2026-12-30,
# glmmTMB 1.1.15.2, lme4 2.1.0), the standard error of a slope was 1.8 times
# the right one for an income of 3000 (glmmTMB, which called the Hessian
# positive definite), and 0.07 to 0.4 times for a calendar year (lme4). The fit
# gets derivatives that do not depend on the units, once, where it enters a
# table (.fit_as_omit()); those of the engine are kept when they hold. A betareg
# fit keeps its variance alone, which is what it gets (.betareg_with_hessian()).
.fit_with_hessian <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    .glmmTMB_with_hessian(fit)
  } else if (inherits(fit, "glmerMod")) {
    .glmer_with_hessian(fit)
  } else if (inherits(fit, "betareg")) {
    .betareg_with_hessian(fit)
  } else {
    fit
  }
}

# The Cholesky factor R of X'X / n. Along a column of the inverse of R, a step
# of 1 moves the linear predictor of the design `X` by 1, in root mean square,
# whatever the units of its columns and however close to each other they are.
.design_scale <- function(X) {
  chol(as.matrix(crossprod(X)) / nrow(X))
}

# The gradient of a glmmTMB fit is exact: its slope along a direction d is H d.
# A fit whose gradient cannot be evaluated any more is left as it is.
.glmmTMB_with_hessian <- function(fit) {
  V <- fit$sdr$cov.fixed
  if (is.null(V) || is.null(fit$obj)) {
    return(fit)
  }
  env <- fit$obj$env
  state <- .glmmTMB_state(env)
  on.exit(list2env(state, envir = env))
  par <- fit$fit$par
  k <- seq_along(par)
  random <- env$random
  # The gradient, then the random effects.
  at <- function(d) c(fit$obj$gr(par + d), env$last.par[random])
  slope <- function(d) {
    tryCatch(
      (at(d) - at(-d)) / 2,
      error = function(e) rep(NA_real_, length(par) + length(random))
    )
  }
  # By REML the coefficients of the mean are among the random effects u, and
  # vcov() reads Q, the precision of all the parameters. Its block of the
  # others is H - Qpu A, with A the slope of u and Qpu the block of the others
  # and u. When glmmTMB corrects `cov.fixed`, it leaves its first H there.
  Q <- fit$sdr$jointPrecision
  Qpu <- if (!is.null(Q)) Q[-random, random, drop = FALSE]
  # H V r is r when V is the inverse of H.
  b <- names(par) %in% c("beta", "betazi", "betadisp")
  if (isTRUE(all(diag(V)[b] > 0))) {
    r <- ifelse(b, rep_len(c(0.01, -0.01), length(par)) / sqrt(abs(diag(V))), 0)
    d <- drop(V %*% r)
    s <- slope(d)
    own <- if (is.null(Q)) {
      r
    } else {
      drop(as.matrix(Q[-random, -random] %*% d + Qpu %*% s[-k]))
    }
    if (isTRUE(all(abs(s[k] - own)[b] < 5e-3 * abs(r[b])))) {
      return(fit)
    }
  }
  # Aliased columns: the Hessian is singular whatever the steps.
  R <- tryCatch(.glmmTMB_scale(fit), error = function(e) NULL)
  if (is.null(R)) {
    return(fit)
  }
  step <- backsolve(R, diag(length(par)))
  D <- do.call(cbind, lapply(k, function(j) slope(1e-3 * step[, j]))) / 1e-3
  H <- crossprod(step, D[k, , drop = FALSE])
  H <- (H + t(H)) / 2
  if (!all(is.finite(H))) {
    return(fit)
  }
  # A curvature of 1e-6: the likelihood is flat along a move of 1 of a linear
  # predictor or of a log standard deviation. That of a variance at 0 is
  # smaller, and positive: the coefficients still have their peak.
  low <- min(eigen(H, symmetric = TRUE, only.values = TRUE)$values)
  peak <- low > 1e-6 ||
    (low > 0 &&
      isTRUE(all(diag(.inverse_information(H))[b] < 1e6)) &&
      .glmmTMB_is_singular(fit))
  if (!peak && isFALSE(fit$sdr$pdHess)) {
    return(fit)
  }
  if (!is.null(Q)) {
    QA <- crossprod(step, as.matrix(Qpu %*% D[-k, , drop = FALSE]))
    Q[-random, -random] <- crossprod(R, H - (QA + t(QA)) / 2) %*% R
    fit$sdr$jointPrecision <- Q
  }
  H <- crossprod(R, H %*% R)
  dimnames(H) <- dimnames(V)
  fit$sdr$cov.fixed <- .inverse_information(H)
  fit$sdr$pdHess <- peak || isTRUE(all(diag(fit$sdr$cov.fixed)[b] > 0))
  fit
}

# .design_scale() of each part of a glmmTMB fit, on the coefficients it
# estimated (`map` may hold some, or make some equal), and 1 for its other
# parameters, which have no unit.
.glmmTMB_scale <- function(fit) {
  par <- fit$fit$par
  env <- fit$obj$env
  at <- env$parList(par)
  R <- diag(length(par))
  designs <- c(beta = "X", betazi = "Xzi", betadisp = "Xdisp")
  for (k in intersect(names(designs), names(par))) {
    X <- env$data[[designs[[k]]]]
    if (length(X) == 0L) {
      X <- env$data[[paste0(designs[[k]], "S")]]
    }
    i <- which(names(par) == k)
    free <- vapply(
      i,
      function(j) {
        par[j] <- par[j] + 1
        env$parList(par)[[k]] - at[[k]]
      },
      at[[k]]
    )
    R[i, i] <- .design_scale(X %*% free)
  }
  R
}

# The deviance of a glmer fit is known, not its gradient. Where a coefficient
# moves by a part h of its standard error and the others follow, it rises by
# the square of h.
.glmer_with_hessian <- function(fit) {
  H <- fit@optinfo$derivs$Hessian
  par <- c(lme4::getME(fit, "theta"), lme4::fixef(fit))
  # Not kept (`calc.derivs = FALSE`, many rows): lme4 takes the variance at
  # fixed variance parameters, and the note says so.
  if (!is.matrix(H) || nrow(H) != length(par)) {
    return(fit)
  }
  dev <- .glmer_deviance(fit)
  if (is.null(dev)) {
    return(fit)
  }
  V <- .inverse_information(H / 2)
  b <- seq_along(par)[-seq_along(lme4::getME(fit, "theta"))]
  if (isTRUE(all(diag(V)[b] > 0))) {
    at <- dev(par)
    rise <- vapply(
      b,
      function(j) {
        d <- 0.03 * V[, j] / sqrt(V[j, j])
        tryCatch(
          (dev(par + d) + dev(par - d)) / 2 - at,
          error = function(e) NA_real_
        )
      },
      numeric(1)
    )
    if (isTRUE(all(abs(rise / 0.03^2 - 1) < 1e-3))) {
      return(fit)
    }
  }
  # Without numDeriv, the fit is read as one that did not keep its Hessian.
  fit@optinfo$derivs$Hessian <- if (spicy_pkg_available("numDeriv")) {
    .glmer_hessian(fit)
  }
  fit
}

# The deviance function of a glmer fit, in its variance parameters then its
# coefficients, on the model frame it keeps. NULL when it does not give back
# the deviance of the fit, or cannot be evaluated at the estimates.
#
# lme4 (2.1.0) starts it from the random effects that go with coefficients of 0.
# It stopped there on a Poisson with the sqrt link, for a level whose rows all
# weigh 0 or a variance at 0, and kept other random effects than those of the
# fit in a Gamma with the identity link. The linear predictor of the estimates
# goes in the offset, so that the start is at the random effects of the fit.
.glmer_deviance <- function(fit) {
  theta <- lme4::getME(fit, "theta")
  beta <- lme4::fixef(fit)
  near <- fit
  near@frame[["(offset)"]] <- (near@frame[["(offset)"]] %||% 0) +
    drop(lme4::getME(fit, "X") %*% beta)
  from <- .merMod_devfun(near)
  if (is.null(from)) {
    return(NULL)
  }
  dev <- function(par) from(par - c(0 * theta, beta))
  at <- tryCatch(dev(c(theta, beta)), error = function(e) NA_real_)
  own <- fit@devcomp$cmp[["dev"]]
  if (isTRUE(abs(at - own) <= 1e-6 * max(1, abs(own)))) dev
}

# The Hessian of that deviance, differentiated along the columns of the
# designs of the fit made orthonormal (.design_scale()): a coefficient moves
# the linear predictor by its predictor, an element of theta by the predictor
# of its random slope. NULL when it cannot be computed.
.glmer_hessian <- function(fit) {
  dev <- .glmer_deviance(fit)
  if (is.null(dev)) {
    return(NULL)
  }
  theta <- lme4::getME(fit, "theta")
  par <- c(theta, lme4::fixef(fit))
  R <- diag(c(.merMod_theta_size(fit), numeric(length(par) - length(theta))))
  b <- seq_along(par) > length(theta)
  R[b, b] <- .design_scale(lme4::getME(fit, "X"))
  step <- backsolve(R, diag(length(par)))
  tryCatch(
    crossprod(
      R,
      numDeriv::hessian(
        function(u) dev(par + drop(step %*% u)),
        numeric(length(par)),
        method.args = list(eps = 1e-2, d = 0, zero.tol = Inf, r = 2)
      ) %*%
        R
    ),
    error = function(e) NULL
  )
}

# The root mean square of the column of the random-effect design that each
# element of theta multiplies: theta holds, by term, the lower triangle of a
# Cholesky factor, whose row i goes with the column i of the term. 1 for a
# structured covariance, which has parameters of its own.
.merMod_theta_size <- function(fit) {
  if (.merMod_structured(fit)) {
    return(rep(1, length(fit@theta)))
  }
  Zt <- lme4::getME(fit, "Zt")
  square <- as.numeric(Zt^2 %*% rep(1, ncol(Zt)))
  unlist(lapply(seq_along(fit@cnms), function(i) {
    k <- length(fit@cnms[[i]])
    # The rows of Zt run over the levels of the term, and in each over its
    # columns.
    at <- seq(fit@Gp[i] + 1L, fit@Gp[i + 1L])
    M <- matrix(sqrt(rowSums(matrix(square[at], k)) / ncol(Zt)), k, k)
    M[lower.tri(M, diag = TRUE)]
  }))
}
