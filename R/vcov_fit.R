# The variance of a fit: one matrix, read here by the classical standard
# errors, the bread of a sandwich, the AME, the Wald tests, the cut-points and
# the pooling over imputed data sets.
#
# It is vcov(fit), but for the classes whose vcov() depends on the units of the
# predictors. For an income in francs, the estimates were right and the
# standard errors were not, without a word: at a mean of 3000 and a standard
# deviation of 1000, a third of the right one for a multinom and half of it for
# a polr (2026-12-30, nnet 7.3-21, MASS 7.3-66). Two causes:
#   * the inverse. The information on a coefficient grows with the square of the
#     unit of its predictor. nnet, MASS and survey take a pseudo-inverse, which
#     sets to 0 the singular values under 1.5e-8 times the largest, those of
#     the other coefficients; flexsurv raises the small eigenvalues of the
#     variance to 1e-8 times the largest, and maxLik gives infinite variances
#     when the eigenvalues span more than 1e12.
#   * the information. optim() differentiates the gradient with steps of 1e-3 on
#     the coefficients, whatever the predictor: over an income of 3000, such a
#     step moves the linear predictor by 3.

# The variance of `fit`, the user's or a refit.
.fit_vcov <- function(fit) {
  if (inherits(fit, "merMod")) {
    .merMod_vcov(fit)
  } else if (inherits(fit, "polr") && !inherits(fit, "stanreg")) {
    .polr_vcov(fit)
  } else if (inherits(fit, "svyolr")) {
    .svyolr_vcov(fit)
  } else if (inherits(fit, "multinom")) {
    .multinom_vcov(fit)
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

# The classes .fit_vcov() does not take from vcov(), for the functions of
# other packages, which would call it.
.OWN_VCOV_CLASSES <- c("polr", "multinom", "zeroinfl", "hurdle")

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

# The information of a model whose rows have a log-likelihood `loglik(at)` that
# depends on the coefficients through linear predictors, `at`, a list. Each of
# the `parts` holds the design `x` and the linear predictor `at` of one of them.
# The log-likelihood is differentiated in the linear predictors, where a step
# of 1e-3 is small whatever the units of the data, and the designs carry the
# result to the coefficients. An error when the log-likelihood is not `fitted`,
# that of the fit.
.rowwise_information <- function(parts, loglik, w, fitted) {
  at <- lapply(parts, `[[`, "at")
  .check_criterion(sum(w * loglik(at)), fitted)
  h <- 1e-3
  moved <- function(i, a, j, b) {
    at[[i]] <- at[[i]] + a
    at[[j]] <- at[[j]] + b
    loglik(at)
  }
  k <- names(parts)
  block <- function(i, j) {
    d <- moved(i, h, j, h) -
      moved(i, h, j, -h) -
      moved(i, -h, j, h) +
      moved(i, -h, j, -h)
    -crossprod(parts[[i]]$x, w * d / (4 * h^2) * parts[[j]]$x)
  }
  do.call(
    rbind,
    lapply(k, function(i) {
      do.call(cbind, lapply(k, function(j) block(i, j)))
    })
  )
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

# ---- multinom ----------------------------------------------------------------

# nnet keeps the coefficients of aliased columns, those of the smallest norm,
# whose variance is the pseudo-inverse of the information.
.multinom_vcov <- function(fit) {
  H <- fit[["Hessian"]] %||% .multinom_information(fit)
  V <- .inverse_information(H)
  if (anyNA(V)) .pseudo_inverse(H) else V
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
  dimnames(V) <- dimnames(H)
  V
}

# The information of a multinom, in the order of its vcov(): the coefficients
# of each category but the first, one category after the other. It is that of
# nnet, whose sum over the rows is written in R.
.multinom_information <- function(fit) {
  X <- stats::model.matrix(fit)
  b <- stats::coef(fit)
  P <- as.matrix(fit$fitted.values)
  if (is.matrix(b)) {
    P <- P[, -1L, drop = FALSE]
    nm <- paste(rep(rownames(b), each = ncol(b)), colnames(b), sep = ":")
  } else {
    nm <- names(b)
  }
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

# ---- polr and svyolr ---------------------------------------------------------

# The variance of a polr, its coefficients then its cut-points. MASS computes a
# Hessian on request only (`Hess = TRUE`): vcov() of another fit refits it on
# the data named in the call, read again where vcov() is called. This one is
# computed for every fit, on the model frame it keeps.
.polr_vcov <- function(fit) {
  .inverse_information(.on_model_frame(fit, .polr_information(fit)))
}

# polr() holds the cut-points minus the linear predictor within 100.
.polr_information <- function(fit) {
  at <- .polr_design(fit)
  .cumulative_information(fit, at, outer = Inf, bound = 100, fit$deviance)
}

.polr_design <- function(fit) {
  mf <- stats::model.frame(fit)
  .cumulative_design(fit, mf, stats::model.weights(mf) %||% 1)
}

# The variance of a svyolr is a sandwich, D M D with D the inverse of the
# information, computed as MASS does (`Hessian` is the inverse of D), and M the
# variance of the sum of the scores under the design. D is taken from the
# information, M is that of the fit. On replicate weights there is no D: the
# variance is that of the estimates over the replicates.
.svyolr_vcov <- function(fit) {
  V <- stats::vcov(fit)
  design <- fit$survey.design
  if (inherits(design, "svyrep.design")) {
    return(V)
  }
  H <- .on_model_frame(fit, {
    w <- .design_weights(design)
    w <- unname(w[w != 0])
    mf <- stats::model.frame(
      fit$terms,
      .design_ame_data(fit),
      xlev = fit$xlevels
    )
    at <- .cumulative_design(fit, mf, w)
    # survey puts the outer cut-points at -100 and 100.
    .cumulative_information(
      fit,
      at,
      outer = 100,
      bound = Inf,
      fit$deviance * mean(w)
    )
  })
  A <- .inverse_information(H) %*% fit$Hessian
  A %*% V %*% t(A)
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

# The observed information of a cumulative-link model at its estimates, its
# coefficients then its cut-points. A row of category y has the probability
# p = F(hi) - F(lo), hi and lo its cut-points minus eta, of gradients
# h = (-x, e_y) and l = (-x, e_(y-1)). With f the density, its score is
# s = (f(hi) h - f(lo) l) / p, and its information
# s s' - (f'(hi) h h' - f'(lo) l l') / p.
#
# The outer cut-points are at -`outer` and `outer`, and hi and lo are held
# within `bound`, as the function that fitted the model has them. The cauchit
# link alone leaves a probability beyond 100 (0.003): the estimates are those
# of that likelihood.
.cumulative_information <- function(fit, at, outer, bound, deviance) {
  y <- as.integer(at$y)
  w <- at$w
  eta <- drop(at$X %*% fit$coefficients) + at$offset
  cut <- c(-outer, fit$zeta, outer)
  link <- .CUMULATIVE_LINKS[[sub("logistic", "logit", fit$method)]]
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
  H
}

# ---- zeroinfl and hurdle -----------------------------------------------------

# The variance of a pscl fit, its count coefficients then its zero ones. The
# log of theta is taken out once the information is inverted, as pscl does.
.pscl_vcov <- function(fit) {
  V <- .inverse_information(.on_model_frame(fit, .pscl_information(fit)))
  nm <- names(stats::coef(fit))
  V <- V[seq_along(nm), seq_along(nm), drop = FALSE]
  dimnames(V) <- list(nm, nm)
  V
}

# The observed information of a zeroinfl or hurdle fit at its estimates, in its
# coefficients, then the log of theta: a row has two linear predictors, that of
# the counts and that of the zeros.
.pscl_information <- function(fit) {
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
  .rowwise_information(parts, loglik, w[on], fit$loglik)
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
  rtrunc <- rep_len(m[["(rtrunc)"]] %||% Inf, nrow(m))
  if (
    isTRUE(fit$dfns$hessian) &&
      !any(is.finite(c(rtrunc, y[y[, "status"] != 1, "time2"])))
  ) {
    H <- fit$opt$hessian
    dimnames(H) <- list(free, free)
    return(H)
  }
  # Each parameter of the distribution has a linear predictor, the variable
  # `eta_*` of the model below.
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
  .rowwise_information(parts, loglik, w, fit$loglik)[free, free, drop = FALSE]
}

# ---- selection ---------------------------------------------------------------

# sampleSelection writes the information of a fit by maximum likelihood, and
# that of the probit of a fit in two steps; maxLik inverts them.
.selection_vcov <- function(fit) {
  V <- stats::vcov(fit)
  if (identical(fit$method, "ml")) {
    on <- !fit$fixed
    V[on, on] <- .inverse_information(-fit$hessian[on, on, drop = FALSE])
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
