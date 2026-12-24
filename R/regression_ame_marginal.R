# The AME of a mixed model over the random effects (`ame_re` of
# table_regression()).
#
# "marginal": each prediction is integrated over the normal distribution
#   of the random effects. For observation i the random part of the
#   linear predictor, z_i'b, is normal with mean 0 and variance
#   tau_i^2 = sum_g z_ig' D_g z_ig whatever the structure (slopes, crossed
#   or nested factors), so E[h(eta_i + z_i'b)] is an integral in one
#   dimension: Gauss-Hermite quadrature. The AME goes through
#   marginaleffects on an envelope object whose coefficients are the
#   fixed effects and the variance parameters, with their joint
#   covariance, so the delta method carries the uncertainty of both
#   (Stata's `margins` after `melogit`, [R] margins p. 1724).
# "conditional": the predictions with the estimated random effects, as
#   marginaleffects computes them by default.
# "zero": the random effects at zero (`re.form = NA`, `level = 0`).
#
# Under an identity link the marginal prediction is the prediction at
# zero, exactly: "marginal" is computed as "zero", without quadrature.

.AME_RE_VALUES <- c("marginal", "conditional", "zero")

# Nodes of the quadrature: 100 to start, doubled for a model while the
# two integrals the AME rests on, the mean of the inverse link and of its
# derivative, move by more than .AME_RE_TOL (relative) from K to 2K nodes
# at the fitted rows; at most .ame_re_node_cap(). A warning when the
# precision reached at the cap is worse than .AME_RE_WARN. The number
# found holds for the whole computation of the model, Jacobian included.
# Under the inverse logit, 100 nodes suffice up to a random-effect SD of
# about 3; an SD of 8 needs 800, an SD of 12 1600.
.AME_RE_NODES <- 100L
.AME_RE_TOL <- 1e-6
.AME_RE_WARN <- 1e-4
.ame_re_node_cap <- function() 1600L

# The requested value for the frames of one table_regression() call
# (NULL: the default of each class); set like `.ame_state$type`.
.ame_re_in_force <- function() {
  .ame_state$re
}

# Nodes and weights of Gauss-Hermite quadrature for the standard normal,
# E[f(V)] ~ sum(w * f(x)) for V ~ N(0, 1): the nodes are the eigenvalues
# of the Jacobi matrix (Golub-Welsch), the weights the Christoffel
# numbers, 1 / sum_k p_k(x)^2 over the orthonormal Hermite polynomials.
# Kept for the session, by number of nodes.
.ame_re_rule <- function(n = .AME_RE_NODES) {
  key <- as.character(n)
  if (!is.null(.ame_state$rules[[key]])) {
    return(.ame_state$rules[[key]])
  }
  i <- seq_len(n - 1L)
  J <- matrix(0, n, n)
  J[cbind(i, i + 1L)] <- J[cbind(i + 1L, i)] <- sqrt(i)
  x <- eigen(J, symmetric = TRUE, only.values = TRUE)$values
  p0 <- rep(1, n)
  p1 <- x
  s <- p0^2 + p1^2
  for (k in seq_len(n - 2L)) {
    p2 <- (x * p1 - sqrt(k) * p0) / sqrt(k + 1)
    p0 <- p1
    p1 <- p2
    s <- s + p1^2
  }
  # Far nodes overflow the polynomials: their weight is zero, and they are
  # left out, so that no node far out times a weight of zero (an inverse
  # link that overflows there, Inf * 0) can make the sum undefined.
  w <- 1 / s
  keep <- is.finite(w) & w > 0
  x <- x[keep]
  w <- w[keep]
  .ame_state$rules[[key]] <- list(nodes = x, weights = w / sum(w))
  .ame_state$rules[[key]]
}

# E[f(eta + sd * V)], V ~ N(0, 1), by observation, under the rule `q`:
# node by node, so that memory stays that of one prediction.
.ame_re_gh <- function(f, eta, sd, q) {
  out <- numeric(length(eta))
  for (k in seq_along(q$nodes)) {
    out <- out + q$weights[k] * f(eta + sd * q$nodes[k])
  }
  out
}

# The number of nodes for a model, at its fitted linear predictors `eta`
# and random-effect SDs `sd`. Two integrals by observation, the mean of
# the inverse link and of its derivative, are computed with n and 2n
# nodes. The nodes double while one of them moves by more than
# .AME_RE_TOL, relative to the larger of its own value and the mean of
# its column: an observation whose derivative is nearly zero weighs
# nothing in the AME and does not hold the doubling. list(n, error):
# `error` is the relative move of the two column means, the averages the
# table shows, between n and 2n nodes (n / 2 and n at the cap); a
# warning when it exceeds .AME_RE_WARN.
.ame_re_nodes <- function(eta, sd, linkinv, mu.eta, fit) {
  both <- function(n) {
    q <- .ame_re_rule(n)
    out <- cbind(
      .ame_re_gh(linkinv, eta, sd, q),
      .ame_re_gh(mu.eta, eta, sd, q)
    )
    if (!all(is.finite(out))) {
      .ame_re_abort_design(
        fit,
        sprintf(
          paste0(
            "Its quadrature is not finite: the random effects are too ",
            "dispersed (SD up to %s on the link scale)."
          ),
          format(signif(max(sd), 3))
        )
      )
    }
    out
  }
  move <- function(a, b) {
    floor <- rep(colMeans(abs(b)), each = nrow(b))
    max(abs(a - b) / pmax(abs(b), floor, .Machine$double.xmin))
  }
  move_mean <- function(a, b) {
    max(
      abs(colMeans(a) - colMeans(b)) /
        pmax(abs(colMeans(b)), .Machine$double.xmin)
    )
  }
  # No rule beyond the cap is built: at the cap, the error is the move
  # from half the cap, an upper bound.
  n <- .AME_RE_NODES
  a <- both(n)
  err <- Inf
  while (2L * n <= .ame_re_node_cap()) {
    b <- both(2L * n)
    err <- move_mean(a, b)
    if (move(a, b) <= .AME_RE_TOL) {
      break
    }
    n <- 2L * n
    a <- b
  }
  if (err > .AME_RE_WARN) {
    spicy_warn(
      c(
        sprintf(
          paste0(
            "The marginal AME of this `%s` fit rests on averages of the ",
            "predictions and of their slopes that move by a relative %s ",
            "between the last two numbers of quadrature nodes."
          ),
          class(fit)[1L],
          format(signif(err, 2))
        ),
        "i" = sprintf(
          paste0(
            "Its random effects are too dispersed (SD up to %s on the ",
            "link scale) for %d nodes."
          ),
          format(signif(max(sd), 3)),
          n
        ),
        "i" = paste0(
          "`ame_re = \"conditional\"` and `ame_re = \"zero\"` give other ",
          "quantities, which need no quadrature."
        )
      ),
      class = "spicy_ame_re_precision"
    )
  }
  list(n = n, error = err)
}

# The value of `ame_re` a fit takes: NA for a fit without random effects
# (the three coincide), the first value of its registry cell when
# `requested` is NULL, `requested` when its cell holds it; an error
# naming the values of the class otherwise.
.ame_re_resolve <- function(fit, requested = .ame_re_in_force()) {
  if (!.ame_re_has_re(fit)) {
    return(NA_character_)
  }
  cls <- .reg_registry_class(fit)
  # A class outside the registry, read by `fallback`, has no AME either.
  if (is.na(cls)) {
    return(NA_character_)
  }
  values <- .reg_ame_re_values(cls, fit)
  # A class without AME (clmm): nothing to choose.
  if (length(values) == 0L) {
    return(NA_character_)
  }
  if (is.null(requested)) {
    return(values[1L])
  }
  if (!requested %in% values) {
    # The condition of the registry cell the fit does not meet.
    cond <- regmatches(
      .REG_AME_RE[[cls]],
      regexpr(paste0(requested, " \\([^)]*\\)"), .REG_AME_RE[[cls]])
    )
    cond <- sub("^[^(]*\\((.*)\\)$", "\\1", cond)
    spicy_abort(
      c(
        sprintf(
          "`ame_re = \"%s\"` is not available for this `%s` fit.",
          requested,
          cls
        ),
        "x" = if (length(cond)) {
          sprintf("It needs a fit with %s.", cond)
        },
        "i" = sprintf(
          "Available: %s.",
          paste0("\"", values, "\"", collapse = ", ")
        )
      ),
      class = "spicy_invalid_input"
    )
  }
  requested
}

# The quantity computed for a resolved value: under an identity link the
# marginal prediction is the prediction at zero, without quadrature.
.ame_re_effective <- function(fit, ame_re) {
  if (identical(ame_re, "marginal") && .ame_re_identity(fit)) "zero" else ame_re
}

# TRUE for a fit with random effects. insight can fail on a fit whose
# call it evaluates again (a sampleSelection fit): not a mixed model.
# insight calls an mmrm fit mixed, but its covariance structure holds no
# random effect.
.ame_re_has_re <- function(fit) {
  if (inherits(fit, "glmmTMB")) {
    return(length(fit$modelInfo$reTrms$cond$cnms) > 0L)
  }
  if (inherits(fit, "mmrm")) {
    return(FALSE)
  }
  .spicy_optional("insight", "The AME column") &&
    isTRUE(tryCatch(insight::is_mixed_model(fit), error = function(e) FALSE))
}

# TRUE for a fit whose link is the identity (an lme by class).
.ame_re_identity <- function(fit) {
  inherits(fit, "lme") ||
    identical(
      tryCatch(stats::family(fit)$link, error = function(e) NA_character_),
      "identity"
    )
}

# The arguments that give marginaleffects the predictions with the random
# effects at zero.
.ame_re_zero_args <- function(fit) {
  if (inherits(fit, "lme")) list(level = 0L) else list(re.form = NA)
}

# ---- The parts of the marginal prediction --------------------------------

# What the envelope needs of a glmer or glmmTMB fit: the fixed effects
# `beta`, the variance parameters `theta` in the parametrisation of the
# engine, their joint covariance `V` (order beta, theta), the linear
# predictor without random effects `eta(beta, newdata)`, the covariance
# blocks `D(theta)` in the order of `cnms`, the random-effect terms, and
# the inverse link. `vc` is a robust matrix of every parameter (glmmTMB
# CR*), aligned by name.
.ame_re_parts <- function(fit, vc = NULL) {
  p <- if (inherits(fit, "glmmTMB")) {
    .ame_re_parts_tmb(fit, vc)
  } else {
    .ame_re_parts_lme4(fit)
  }
  fam <- stats::family(fit)
  p$linkinv <- fam$linkinv
  # The fitted rows, with the raw variables a transformed term hides
  # (`scale(x)` alone keeps no `x`), for the guards of .ame_re_design().
  mf <- stats::model.frame(fit)
  rd <- tryCatch(insight::get_data(fit, verbose = FALSE), error = function(e) {
    NULL
  })
  if (is.data.frame(rd) && nrow(rd) == nrow(mf)) {
    miss <- setdiff(names(rd), names(mf))
    mf[miss] <- rd[miss]
  }
  p <- .ame_re_design(p, mf, fit)
  names(p$theta) <- paste0(".theta", seq_along(p$theta))
  dimnames(p$V) <- list(c(names(p$beta), names(p$theta)))[c(1L, 1L)]
  # A joint covariance the delta method can use: finite and positive
  # definite (not so for a singular Hessian). Only the block of beta and
  # theta counts: glmmTMB's `pdHess` is false as well when a dispersion
  # parameter alone runs off (a negative binomial near the Poisson).
  ev <- if (all(is.finite(p$V))) {
    eigen(p$V, symmetric = TRUE, only.values = TRUE)$values
  }
  if (is.null(ev) || min(ev) <= 0) {
    .ame_re_abort_design(
      fit,
      "The joint covariance of its fixed effects and variance parameters is not positive definite."
    )
  }
  # The covariance blocks must move with theta, or the delta method would
  # hold them fixed without saying so (a covariance given by `equalto()`).
  # Compared exactly: a variance near zero moves by little.
  if (identical(unlist(p$D(p$theta + 0.05)), unlist(p$D(p$theta)))) {
    .ame_re_abort_design(
      fit,
      "Its covariance does not move with its variance parameters."
    )
  }
  # The number of nodes, once for the model, at its fitted rows.
  sd <- sqrt(pmax(.ame_re_tau2(p, p$D(p$theta), mf), 0))
  # One value per row of `mf`: a na.exclude fit reaches this point as its
  # na.omit twin (.fit_as_omit()), so predict() does not pad.
  eta <- as.numeric(stats::predict(fit, re.form = NA, type = "link"))
  # The quadrature averages the inverse link: the mean of the response
  # must be it (not so for a truncated, zero-inflated or ordered model,
  # whatever family the registry does not yet know).
  mu <- as.numeric(stats::predict(fit, re.form = NA, type = "response"))
  if (length(eta) != length(sd) || length(mu) != length(sd)) {
    .ame_re_abort_design(
      fit,
      "Its predictions do not match the rows of its model frame."
    )
  }
  if (!isTRUE(all.equal(p$linkinv(eta), mu, tolerance = 1e-8))) {
    .ame_re_abort_design(
      fit,
      "Its mean is not the inverse link of its linear predictor."
    )
  }
  p$nodes <- .ame_re_nodes(eta, sd, p$linkinv, fam$mu.eta, fit)
  p$rule <- .ame_re_rule(p$nodes$n)
  p
}

.ame_re_parts_lme4 <- function(fit) {
  beta <- lme4::fixef(fit)
  theta <- lme4::getME(fit, "theta")
  nt <- length(theta)
  H <- fit@optinfo$derivs$Hessian
  if (!is.matrix(H) || nrow(H) != nt + length(beta)) {
    H <- .ame_re_lme4_hessian(fit, c(theta, beta))
  }
  # The Hessian of the deviance in (theta, beta): the covariance is twice
  # its inverse, whose beta block is vcov(fit).
  V <- tryCatch(2 * solve(H), error = function(e) {
    matrix(NA_real_, nrow(H), ncol(H))
  })
  o <- c(nt + seq_along(beta), seq_len(nt))
  list(
    beta = beta,
    theta = theta,
    V = V[o, o],
    cnms = fit@cnms,
    # findbars() has moved from lme4 to reformulas (lme4 >= 1.1-36).
    bars = if (requireNamespace("reformulas", quietly = TRUE)) {
      reformulas::findbars(stats::formula(fit))
    } else {
      lme4::findbars(stats::formula(fit)) # nocov
    },
    D = function(th) {
      cp <- fit
      cp@theta <- unname(th)
      # lme4 >= 2.0 reads the covariance structures stored with the fit,
      # each set from theta by its own method.
      rc <- attr(fit, "reCovs")
      if (!is.null(rc)) {
        set <- getExportedValue("lme4", "setTheta")
        len <- getExportedValue("lme4", "getThetaLength")
        pos <- 0L
        for (i in seq_along(rc)) {
          rc[[i]] <- set(rc[[i]], unname(th), pos)
          pos <- pos + len(rc[[i]])
        }
        attr(cp, "reCovs") <- rc
      }
      lapply(unclass(lme4::VarCorr(cp)), as.matrix)
    },
    eta = function(b, nd) {
      cp <- fit
      cp@beta <- unname(b)
      stats::predict(cp, newdata = nd, re.form = NA, type = "link")
    }
  )
}

# The Hessian of the deviance of a glmer fit that did not store it,
# computed numerically on its deviance function. When that fails, an
# error that names the cause, the remedy of that cause, and the other
# values of `ame_re`.
.ame_re_lme4_hessian <- function(fit, par) {
  refuse <- function(why, remedy = NULL) {
    spicy_abort(
      c(
        "The marginal AME of this `glmerMod` fit cannot be computed.",
        "x" = paste0(
          "The joint covariance of the fixed effects and the variance ",
          "parameters is not available: ",
          why,
          "."
        ),
        "i" = "Use `ame_re = \"conditional\"` or `ame_re = \"zero\"`.",
        "i" = remedy
      ),
      class = "spicy_invalid_input"
    )
  }
  if (isTRUE(lme4::getME(fit, "devcomp")$dims[["nAGQ"]] == 0)) {
    refuse(
      "a fit with `nAGQ = 0` does not estimate them jointly",
      "Or refit with `nAGQ = 1`."
    )
  }
  if (!spicy_pkg_available("numDeriv")) {
    refuse(
      "its Hessian was not stored and the numDeriv package is not installed",
      "Or install numDeriv."
    )
  }
  dd <- tryCatch(stats::update(fit, devFunOnly = TRUE), error = function(e) e)
  if (inherits(dd, "error")) {
    refuse(
      paste0(
        "its Hessian was not stored, and its deviance function cannot be ",
        "rebuilt (",
        conditionMessage(dd),
        ")"
      ),
      paste0(
        "Or make the data of the fit available again, or refit with ",
        "`control = glmerControl(calc.derivs = TRUE)`."
      )
    )
  }
  H <- tryCatch(numDeriv::hessian(dd, unname(par)), error = function(e) NULL)
  if (is.null(H) || !all(is.finite(H)) || nrow(H) != length(par)) {
    refuse("its Hessian is not finite")
  }
  H
}

.ame_re_parts_tmb <- function(fit, vc = NULL) {
  beta <- glmmTMB::fixef(fit)$cond
  par <- fit$fit$par
  rs <- fit$modelInfo$reStruc$condReStruc
  # Structures not checked against an exact oracle: no fit of `mat()`
  # converged in the checks; `propto()` fixes part of its theta (`map`),
  # which the joint vector does not hold.
  cs <- unlist(lapply(rs, function(s) names(s$blockCode)))
  if (any(cs %in% c("mat", "propto"))) {
    .ame_re_abort_design(
      fit,
      sprintf(
        "Its `%s()` covariance structure is not supported.",
        cs[cs %in% c("mat", "propto")][1L]
      )
    )
  }
  nt <- sum(vapply(rs, function(s) s$blockNumTheta, numeric(1)))
  ith <- which(names(par) == "theta")[seq_len(nt)]
  ifull <- which(names(fit$fit$parfull) == "theta")[seq_len(nt)]
  V <- vc %||% stats::vcov(fit, full = TRUE)
  vt <- grep("^theta_", colnames(V))[seq_len(nt)]
  vb <- match(names(beta), colnames(V))
  if (anyNA(c(ith, ifull, vt, vb))) {
    .ame_re_abort_design(
      fit,
      "Some fixed effects or variance parameters are not estimated (`map`)."
    )
  }
  ib <- which(names(par) == "beta")[seq_along(beta)]
  list(
    beta = beta,
    theta = par[ith],
    V = V[c(vb, vt), c(vb, vt)],
    cnms = fit$modelInfo$reTrms$cond$cnms,
    bars = lapply(names(rs), str2lang),
    D = function(th) {
      cp <- fit
      cp$fit$parfull[ifull] <- th
      lapply(glmmTMB::VarCorr(cp)$cond, function(m) {
        matrix(m, nrow(m), dimnames = dimnames(m))
      })
    },
    eta = function(b, nd) {
      np <- par
      np[ib] <- b
      as.numeric(stats::predict(
        fit,
        newdata = nd,
        re.form = NA,
        type = "link",
        newparams = np,
        allow.new.levels = TRUE
      ))
    }
  )
}

# The random-effect design, term by term: `p` with
#   xlev  the levels of the factors of the random-effect terms, as fitted;
#   pv    the data-dependent variables of the fit (scale(), poly(), ns())
#         in the form that predicts on new data (`predvars`), by name;
#   terms the left-hand side of each term of `cnms` (the order of the
#         covariance blocks), found by its grouping factor and its columns.
# Terms that share both have the same design, so any pairing among them
# gives the same variance. Two guards, on the fitted rows `mf`: the
# designs rebuilt must give the fit's own (the sum of squares of each
# row of Z), and a row must not depend on the other rows, which is what
# the AME needs on shifted data.
.ame_re_design <- function(p, mf, fit) {
  vars <- unique(unlist(lapply(p$bars, function(b) all.vars(b[[2L]]))))
  lv <- lapply(mf[intersect(vars, names(mf))], function(x) {
    if (is.factor(x)) {
      levels(x)
    } else if (is.character(x)) {
      sort(unique(x))
    }
  })
  p$xlev <- lv[lengths(lv) > 0L]
  tt <- attr(mf, "terms")
  pv <- as.list(attr(tt, "predvars"))[-1L]
  names(pv) <- vapply(as.list(attr(tt, "variables"))[-1L], deparse1, "")
  p$pv <- pv
  p$env <- environment(stats::formula(fit)) %||% globalenv()
  Z <- lapply(p$bars, function(b) {
    tryCatch(.ame_re_z(p, b[[2L]], mf), error = function(e) NULL)
  })
  grp <- vapply(p$bars, function(b) deparse1(b[[3L]]), "")
  keys <- paste(
    grp,
    vapply(Z, function(z) paste(colnames(z) %||% "?", collapse = "\r"), "")
  )
  ncols <- vapply(Z, function(z) NCOL(z) * !is.null(z), numeric(1))
  used <- logical(length(p$bars))
  j <- vapply(
    seq_along(p$cnms),
    function(k) {
      w <- paste(names(p$cnms)[k], paste(p$cnms[[k]], collapse = "\r"))
      j <- which(keys == w & !used)[1L]
      # glmmTMB names the columns of a matrix term by number ("1", "2"):
      # the same grouping factor and number of columns, which the guard
      # below then checks.
      if (is.na(j)) {
        j <- which(
          grp == names(p$cnms)[k] & ncols == length(p$cnms[[k]]) & !used
        )[1L]
      }
      if (is.na(j)) {
        .ame_re_abort_design(
          fit,
          "A random-effect term does not match the design of the fit."
        )
      }
      used[j] <<- TRUE
      j
    },
    integer(1)
  )
  p$terms <- lapply(p$bars[j], `[[`, 2L)
  # The sum of squares of each row of Z, by term (n x terms).
  ss <- function(nd) {
    matrix(
      unlist(lapply(p$terms, function(t) rowSums(.ame_re_z(p, t, nd)^2))),
      nrow(nd)
    )
  }
  mine <- ss(mf)
  # The same from the Z of the fit, whose columns come in blocks by term
  # in the order of `cnms`: Z (n x q) for glmmTMB, Zt (q x n) for lme4.
  tmb <- inherits(fit, "glmmTMB")
  if (tmb) {
    Z <- fit$obj$env$data$Z
    rs <- fit$modelInfo$reStruc$condReStruc
    ends <- cumsum(vapply(
      rs,
      function(s) s$blockReps * s$blockSize,
      numeric(1)
    ))
  } else {
    Z <- lme4::getME(fit, "Zt")
    ends <- lme4::getME(fit, "Gp")[-1L]
  }
  ref <- if (!is.null(Z) && utils::tail(ends, 1L) == dim(Z)[1L + tmb]) {
    matrix(
      unlist(lapply(seq_along(ends), function(k) {
        q <- (c(0, ends)[k] + 1):ends[k]
        if (tmb) {
          as.numeric(Z[, q, drop = FALSE]^2 %*% rep(1, length(q)))
        } else {
          as.numeric(rep(1, length(q)) %*% Z[q, , drop = FALSE]^2)
        }
      })),
      nrow(mf)
    )
  }
  if (
    !identical(dim(ref), dim(mine)) ||
      !isTRUE(all.equal(mine, ref, tolerance = 1e-8))
  ) {
    .ame_re_abort_design(
      fit,
      "Its random-effect design could not be rebuilt term by term."
    )
  }
  odd <- seq.int(1L, nrow(mf), by = 2L)
  part <- tryCatch(ss(mf[odd, , drop = FALSE]), error = function(e) NULL)
  if (
    is.null(part) ||
      !isTRUE(all.equal(part, mine[odd, , drop = FALSE], tolerance = 1e-8))
  ) {
    .ame_re_abort_design(
      fit,
      "A variable of its random effects is transformed by a function of the whole data, which the fit does not store for prediction.",
      "or compute the variable in the data before fitting"
    )
  }
  p
}

# The design of a random-effect term on `nd`: one column per column of
# the term, as model.matrix() builds it when the model is fitted, with
# the data-dependent variables in their fitted form.
.ame_re_z <- function(p, lhs, nd) {
  # Evaluated where the model formula was written (a local `ns`).
  tt <- stats::terms(stats::as.formula(call("~", lhs), env = p$env))
  v <- as.list(attr(tt, "variables"))[-1L]
  key <- vapply(v, deparse1, "")
  hit <- key %in% names(p$pv)
  v[hit] <- p$pv[key[hit]]
  # Without its raw variables, a variable is read as fitted.
  raw <- vapply(v, function(e) all(all.vars(e) %in% names(nd)), logical(1))
  fitted <- !raw & key %in% names(nd)
  v[fitted] <- lapply(key[fitted], as.name)
  attr(tt, "predvars") <- as.call(c(quote(list), v))
  mf <- stats::model.frame(
    tt,
    nd,
    na.action = stats::na.pass,
    xlev = p$xlev[intersect(names(p$xlev), all.vars(lhs))]
  )
  stats::model.matrix(tt, mf)
}

# The variance of the random part of the linear predictor, by
# observation of `nd`, under the covariance blocks `D`.
.ame_re_tau2 <- function(p, D, nd) {
  tau2 <- numeric(nrow(nd))
  for (k in seq_along(p$terms)) {
    Z <- .ame_re_z(p, p$terms[[k]], nd)
    tau2 <- tau2 + rowSums((Z %*% D[[k]]) * Z)
  }
  tau2
}

.ame_re_abort_design <- function(fit, why, also = NULL) {
  spicy_abort(
    c(
      sprintf(
        "The marginal AME of this `%s` fit cannot be computed.",
        class(fit)[1L]
      ),
      "x" = why,
      "i" = paste0(
        "Use `ame_re = \"conditional\"` or `ame_re = \"zero\"`",
        if (!is.null(also)) paste0(", ", also),
        "."
      )
    ),
    class = "spicy_invalid_input"
  )
}

# ---- The envelope marginaleffects differentiates ---------------------------

.AME_RE_CLASS <- "spicy_ame_re"

.ame_re_envelope <- function(fit, p) {
  structure(
    list(fit = fit, p = p, coef = c(p$beta, p$theta)),
    class = .AME_RE_CLASS
  )
}

# The marginal prediction of each row of `newdata`: the mean of the
# inverse link over the quadrature nodes.
.ame_re_predict <- function(p, beta, theta, newdata) {
  eta <- p$eta(beta, newdata)
  sd <- sqrt(pmax(.ame_re_tau2(p, p$D(theta), newdata), 0))
  .ame_re_gh(p$linkinv, eta, sd, p$rule)
}

#' @exportS3Method marginaleffects::get_coef
#' @noRd
get_coef.spicy_ame_re <- function(model, ...) {
  model$coef
}

#' @exportS3Method marginaleffects::set_coef
#' @noRd
set_coef.spicy_ame_re <- function(model, coefs, ...) {
  model$coef[names(coefs)] <- coefs
  model
}

#' @exportS3Method marginaleffects::get_predict
#' @noRd
get_predict.spicy_ame_re <- function(model, newdata, type = "response", ...) {
  p <- model$p
  est <- .ame_re_predict(
    p,
    model$coef[names(p$beta)],
    model$coef[names(p$theta)],
    newdata
  )
  out <- data.frame(estimate = as.numeric(est))
  if (!is.null(newdata[["rowid"]])) {
    out <- data.frame(rowid = newdata[["rowid"]], estimate = out$estimate)
  }
  out
}

# The AME table of `fit` under `ame_re` (resolved, "zero" or "marginal"):
# the arguments of .spicy_avg_ame() rewritten for the quantity. "zero"
# adds the argument that sets the random effects to zero; "marginal"
# replaces the fit by its envelope on the parts `p` (.ame_re_parts(),
# computed by the caller so that a refusal is an error), with their joint
# covariance, the data and the variables of the fit.
.ame_re_call <- function(fit, ame_re, ame_type, p, newdata, args) {
  # Without its random effects, glmmTMB predicts from data where every name
  # of the formula they lack is missing, a constant (`m` of `I(x - m)`)
  # included: it is given as a column, and has no AME.
  if (inherits(fit, "glmmTMB")) {
    args$variables <- .ame_without_constants(fit, args$variables, newdata)
    for (v in setdiff(all.vars(stats::formula(fit)), names(newdata))) {
      value <- get0(v, .ame_formula_env(fit), mode = "numeric")
      if (length(value) == 1L) {
        newdata[[v]] <- value
        args$newdata <- newdata
      }
    }
  }
  if (identical(ame_re, "zero")) {
    return(do.call(
      .spicy_avg_ame,
      c(list(fit, ame_type), args, .ame_re_zero_args(fit))
    ))
  }
  env <- .ame_re_envelope(fit, p)
  env <- marginaleffects::set_modeldata(env, newdata)
  old <- options(
    marginaleffects_model_classes = unique(c(
      getOption("marginaleffects_model_classes"),
      .AME_RE_CLASS
    ))
  )
  on.exit(options(old), add = TRUE)
  args$vcov <- p$V
  args$newdata <- newdata
  # The variables of the conditional path: the fixed predictors of the
  # mean, not those of a dispersion formula (a fit with a zi part is not
  # marginal).
  args$variables <- args$variables %||%
    insight::find_predictors(
      fit,
      effects = "fixed",
      component = "conditional",
      flatten = TRUE
    )
  do.call(.spicy_avg_ame, c(list(env, ame_type), args))
}
