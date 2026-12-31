# ---------------------------------------------------------------------------
# An AME oracle independent of marginaleffects.
#
# The AME is recomputed from the coefficients: the model's predictions
# rebuilt by hand, a centered difference for a continuous predictor (step
# 1e-4 times its range, marginaleffects' default) or the contrast with the
# reference level for a factor, averaged with the weights. Its standard
# error is the delta method on a numDeriv Jacobian, with the coefficient
# variance aligned BY NAME on the coefficient vector.
#
#   prep(nd)     the design of a data set (X and offset), built once
#   pfun(b, D)   the n x K prediction matrix at coefficients b, its
#                columns named by the outcome categories when K > 1
#
# ame_oracle() returns a data frame keyed "term|category" (NA for a
# single outcome); ame_spicy() returns spicy's AME rows under the same
# keys. With `gap`, a function of the predictor, the AME of a continuous
# predictor is that of an increase of gap(x) from its value.
# ---------------------------------------------------------------------------
ame_oracle <- function(prep, pfun, beta, V, d, vars, w = NULL, gap = NULL) {
  stopifnot(!is.null(names(beta)), !anyDuplicated(names(beta)))
  V <- as.matrix(V)[names(beta), names(beta), drop = FALSE]
  w <- w %||% rep(1, nrow(d))
  setups <- list()
  for (v in vars) {
    x <- d[[v]]
    if (is.factor(x)) {
      lv <- levels(x)
      for (l in lv[-1L]) {
        lo <- hi <- d
        lo[[v]] <- factor(rep(lv[1L], nrow(d)), levels = lv)
        hi[[v]] <- factor(rep(l, nrow(d)), levels = lv)
        setups[[paste0(v, l)]] <- list(lo = prep(lo), hi = prep(hi), h = 1)
      }
    } else if (all(x %in% c(0, 1))) {
      # A 0/1 numeric predictor: the contrast of 1 with 0, as spicy reports it.
      lo <- hi <- d
      lo[[v]] <- 0
      hi[[v]] <- 1
      setups[[v]] <- list(lo = prep(lo), hi = prep(hi), h = 1)
    } else if (!is.null(gap)) {
      hi <- d
      hi[[v]] <- x + gap(x)
      setups[[v]] <- list(lo = prep(d), hi = prep(hi), h = 1)
    } else {
      h <- 1e-4 * diff(range(x))
      lo <- hi <- d
      lo[[v]] <- x - h / 2
      hi[[v]] <- x + h / 2
      setups[[v]] <- list(lo = prep(lo), hi = prep(hi), h = h)
    }
  }
  f <- function(b) {
    names(b) <- names(beta)
    unlist(lapply(names(setups), function(k) {
      s <- setups[[k]]
      P <- as.matrix(pfun(b, s$hi)) - as.matrix(pfun(b, s$lo))
      r <- colSums(w * P) / (sum(w) * s$h)
      names(r) <- paste(k, if (ncol(P) == 1L) NA else colnames(P), sep = "|")
      r
    }))
  }
  est <- f(beta)
  J <- numDeriv::jacobian(f, unname(beta))
  data.frame(
    key = names(est),
    est = unname(est),
    se = sqrt(rowSums((J %*% V) * J))
  )
}

# The design of a right-hand side whose predvars (the coefficients of
# poly(), the centre of scale()) are fixed on the estimation data d.
ame_prep_rhs <- function(rhs, d) {
  tt <- attr(stats::model.frame(rhs, d), "terms")
  xlev <- stats::.getXlevels(tt, stats::model.frame(tt, d))
  function(nd) {
    mf <- stats::model.frame(tt, nd, xlev = xlev, na.action = stats::na.pass)
    list(
      X = stats::model.matrix(tt, mf),
      off = stats::model.offset(mf) %||% 0
    )
  }
}

# Predictions of a single-index model through its inverse link.
ame_pf_link <- function(linkinv) {
  function(b, D) linkinv(drop(D$X %*% b[colnames(D$X)]) + D$off)
}

# The covariance matrix of a flic fit, `firth` the logistf fit it corrects:
# the inverse of the information of a logistic regression at the FLIC
# predictions, the block of the slopes such that their covariance is the
# one of the Firth fit.
ame_flic_V <- function(fit, firth) {
  X <- stats::model.matrix(attr(firth$model, "terms"), firth$model)
  w <- firth$model[["(weights)"]] %||% rep(1, nrow(X))
  p <- stats::plogis(drop(X %*% stats::coef(fit)))
  s <- sum(w * p * (1 - p))
  m <- colSums(X[, -1L, drop = FALSE] * (w * p * (1 - p)))
  info <- rbind(
    c(s, m),
    cbind(m, solve(firth$var[-1L, -1L, drop = FALSE]) + tcrossprod(m) / s)
  )
  V <- solve(unname(info))
  dimnames(V) <- list(colnames(X), colnames(X))
  V
}

# The AME of a survreg fit on its median, inv(X b + offset + q * scale) with q
# the median of the standard distribution, as a function of the coefficients
# and of the logarithm of the scale. `stratum` gives the row of a data set its
# scale, among those of the fit.
ame_survreg_oracle <- function(
  fit,
  rhs,
  d,
  vars,
  V = stats::vcov(fit),
  w = NULL,
  stratum = function(nd) rep(1L, nrow(nd))
) {
  min_extreme <- c("weibull", "exponential", "rayleigh", "extreme")
  q <- if (fit$dist %in% min_extreme) log(log(2)) else 0
  raw_time <- fit$dist %in% c("gaussian", "logistic", "t", "extreme")
  inv <- if (raw_time) identity else exp
  nm <- rownames(stats::vcov(fit))
  dimnames(V) <- list(nm, nm)
  p <- seq_along(stats::coef(fit))
  free <- length(nm) > length(p)
  beta <- c(stats::coef(fit), if (free) log(fit$scale))
  design <- ame_prep_rhs(rhs, d)
  prep <- function(nd) c(design(nd), list(s = stratum(nd)))
  pf <- function(b, D) {
    scale <- if (free) exp(b[-p]) else fit$scale
    inv(drop(D$X %*% b[p]) + D$off + q * unname(scale)[D$s])
  }
  ame_oracle(prep, pf, stats::setNames(beta, nm), V, d, vars, w)
}

# The law of each row of `d` in an extended-support beta regression of
# betareg, at the parameters `b`, in the order of vcov(fit, phi = TRUE): mu,
# phi and nu.
xbeta_law <- function(fit, b, d) {
  n_mu <- length(fit$coefficients$mu)
  n_phi <- length(fit$coefficients$phi)
  value <- function(part, b) {
    tt <- stats::delete.response(fit$terms[[part]])
    mf <- stats::model.frame(tt, d, xlev = fit$levels[[part]])
    eta <- drop(stats::model.matrix(tt, mf) %*% b)
    fit$link[[part]]$linkinv(eta + (stats::model.offset(mf) %||% 0))
  }
  list(
    mu = value("mu", b[seq_len(n_mu)]),
    phi = value("phi", b[n_mu + seq_len(n_phi)]),
    nu = if (length(b) > n_mu + n_phi) exp(b[[length(b)]]) else fit$nu
  )
}

# The AME of such a fit on the mean of its outcome (Kosmidis & Zeileis 2026,
# eq. 7 and 8): P(Y = 1) and the integral of y times its density between 0 and
# 1, on Gauss-Legendre points. When nu is estimated, the mean of both over the
# exceedance, on the points of the quadrature of the fit. The variance of the
# parameters is the one the table reads (.fit_as_omit()).
ame_xbeta_oracle <- function(
  fit,
  d,
  vars,
  V = stats::vcov(.fit_as_omit(fit), phi = TRUE),
  w = NULL
) {
  points <- statmod::gauss.quad(60, "legendre")
  reach <- if (fit$dist == "xbetax") {
    statmod::gauss.quad(fit$control$quad, "laguerre")
  } else {
    list(nodes = 1, weights = 1)
  }
  pf <- function(b, D) {
    law <- xbeta_law(fit, b, D)
    p <- law$mu * law$phi
    q <- (1 - law$mu) * law$phi
    y <- rep((points$nodes + 1) / 2, each = nrow(D))
    at <- function(u) {
      s <- 1 + 2 * u
      f <- stats::dbeta((y + u) / s, p, q) / s
      drop(matrix(y * f, nrow(D)) %*% points$weights) /
        2 +
        stats::pbeta((1 + u) / s, p, q, lower.tail = FALSE)
    }
    drop(vapply(reach$nodes * law$nu, at, p) %*% reach$weights)
  }
  beta <- stats::setNames(
    unlist(fit$coefficients),
    rownames(stats::vcov(fit, phi = TRUE))
  )
  ame_oracle(identity, pf, beta, V, d, vars, w)
}

# spicy's AME rows, keyed as ame_oracle() keys them. marginaleffects'
# default Jacobian is a forward difference whose rounding error reaches
# 1e-4 of an SE in a nonlinear model: Richardson's (numDeriv) brings it
# below 1e-7, so a 1e-6 comparison tests the computation, not the step.
ame_spicy <- function(fit, ...) {
  op <- options(marginaleffects_numDeriv = list(method = "Richardson"))
  on.exit(options(op), add = TRUE)
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  a <- lo[
    lo$estimate_type == "ame" &
      !(lo$is_reference %in% TRUE) &
      !is.na(lo$estimate),
  ]
  grp <- if ("outcome_level" %in% names(a)) {
    as.character(a$outcome_level)
  } else {
    rep(NA_character_, nrow(a))
  }
  term <- a$term
  pre <- !is.na(grp) & startsWith(term, paste0(grp, ": "))
  term[pre] <- substring(term[pre], nchar(grp[pre]) + 3L)
  data.frame(
    key = paste(term, grp, sep = "|"),
    est = a$estimate,
    se = a$std.error
  )
}

# Every oracle row met in spicy's table, point and SE within `tol`
# (relative).
expect_ame_matches <- function(sp, or, tol = 1e-6) {
  testthat::expect_setequal(sp$key, or$key)
  i <- match(or$key, sp$key)
  testthat::expect_equal(sp$est[i], or$est, tolerance = tol)
  testthat::expect_equal(sp$se[i], or$se, tolerance = tol)
}

# Data for the AME tests: a continuous x and z, a three-level factor grp,
# sampling weights sw, clusters and an exposure. Two names are avoided
# because survey 4.5 evaluates its own variables inside the data on a
# replicate design: svyglm() fails on a column `g`, and svyolr() takes a
# column `w` for every replicate weight, which gives a zero variance.
ame_test_data <- function(n = 300, seed = 20261119) {
  set.seed(seed)
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::runif(n, 0, 3),
    grp = factor(sample(c("a", "b", "c"), n, TRUE)),
    sw = stats::runif(n, 0.5, 2),
    expo = stats::runif(n, 0.5, 3)
  )
  d$id <- rep(seq_len(n / 5), each = 5)
  ge <- c(a = 0, b = 0.4, c = -0.3)[as.character(d$grp)]
  lin <- 0.3 + 0.5 * d$x + ge + 0.6 * sin(d$z)
  d$y <- lin + stats::rnorm(n)
  d$yb <- stats::rbinom(n, 1, stats::plogis(lin - 0.3))
  d$cnt <- stats::rpois(
    n,
    exp(-0.5 + 0.3 * d$x + ge / 2 + 0.2 * d$z + log(d$expo))
  )
  lat <- lin + stats::rlogis(n)
  d$ord <- cut(
    lat,
    stats::quantile(lat, c(0, 1 / 3, 2 / 3, 1)),
    include.lowest = TRUE,
    labels = c("lo", "mid", "hi")
  )
  d
}

# marginaleffects reads the random effects of a glmmTMB fit at the last
# point TMB evaluated, which sdreport() leaves off the optimum; spicy holds
# them at the optimum (.spicy_avg_ame()). An oracle that calls
# marginaleffects on the fit holds it there too. Other classes pass as
# they are.
at_optimum <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    env <- fit$obj$env
    env$last.par <- env$last.par.best
  }
  invisible(fit)
}

# The quantity of a mixed model's AME for the frames built in the calling
# test (`ame_re` of table_regression(), which sets it for its own call):
# "conditional" is the AME of spicy 0.14.1, the one avg_slopes() computes
# by default.
local_ame_re <- function(value, env = parent.frame()) {
  old <- .ame_state$re
  .ame_state$re <- value
  withr::defer(.ame_state$re <- old, envir = env)
}
