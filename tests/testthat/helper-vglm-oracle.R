# ---------------------------------------------------------------------------
# The AME of a VGAM::vglm() fit by hand, on ame_oracle() (helper-ame-oracle.R).
#
# Independent of VGAM but for coef() and vcov(): the linear predictors are
# built from the names of the coefficients ("x" enters every one, "x:2" the
# second), and the probabilities or the mean from the formula of the family.
# ---------------------------------------------------------------------------
vglm_oracle_eta <- function(b, D, M) {
  col <- colnames(D$X)
  vapply(
    seq_len(M),
    function(j) {
      own <- paste0(col, ":", j)
      bj <- ifelse(own %in% names(b), b[own], b[col])
      drop(D$X %*% bj) + D$off
    },
    numeric(nrow(D$X))
  )
}

# From the probabilities h of stopping at each category, taken in order.
vglm_oracle_stop <- function(h) {
  left <- cbind(1, t(apply(1 - h, 1L, cumprod)))
  cbind(h, 1) * left
}

vglm_oracle_probs <- function(family, eta, cdf, reverse, ref) {
  K <- ncol(eta) + 1L
  back <- K:1
  switch(
    family,
    cumulative = {
      # P(Y <= j), or P(Y >= j + 1) under `reverse`.
      cum <- cdf(if (reverse) -eta else eta)
      cbind(cum, 1) - cbind(0, cum)
    },
    acat = {
      e <- exp(cbind(0, t(apply(if (reverse) -eta else eta, 1L, cumsum))))
      e / rowSums(e)
    },
    sratio = if (reverse) {
      # P(Y = j + 1 | Y <= j + 1): stopping from the top.
      vglm_oracle_stop(cdf(eta[, (K - 1L):1]))[, back]
    } else {
      vglm_oracle_stop(cdf(eta))
    },
    cratio = if (reverse) {
      vglm_oracle_stop(1 - cdf(eta[, (K - 1L):1]))[, back]
    } else {
      vglm_oracle_stop(1 - cdf(eta))
    },
    multinomial = {
      e <- matrix(1, nrow(eta), K)
      e[, -ref] <- exp(eta)
      e / rowSums(e)
    }
  )
}

vglm_oracle_mean <- function(family, eta, size, cdf) {
  mu <- exp(eta)
  switch(
    family,
    poissonff = mu,
    negbinomial = mu,
    pospoisson = mu / (1 - exp(-mu)),
    posnegbinomial = mu / (1 - (size / (size + mu))^size),
    binomialff = cdf(eta),
    betabinomial = cdf(eta),
    tobit = eta
  )
}

# `rhs` the right-hand side with its offsets, `lev` the categories, NULL for
# a model of a mean, `V` the covariance matrix of the coefficients.
vglm_ame_oracle <- function(
  fit,
  d,
  rhs,
  vars,
  lev = NULL,
  w = NULL,
  cdf = stats::plogis,
  reverse = FALSE,
  ref = length(lev),
  V = VGAM::vcov(fit)
) {
  family <- fit@family@vfamily[1L]
  pf <- function(b, D) {
    if (is.null(lev)) {
      eta <- drop(vglm_oracle_eta(b, D, 1L))
      size <- if ("(Intercept):2" %in% names(b)) exp(b[["(Intercept):2"]])
      return(vglm_oracle_mean(family, eta, size, cdf))
    }
    eta <- vglm_oracle_eta(b, D, length(lev) - 1L)
    P <- vglm_oracle_probs(family, eta, cdf, reverse, ref)
    colnames(P) <- lev
    P
  }
  ame_oracle(
    ame_prep_rhs(rhs, d),
    pf,
    VGAM::coef(fit),
    V,
    d,
    vars,
    w
  )
}

# The oracle of a vgam() fit with sm.os() or sm.ps() terms: the predictions
# of VGAM itself at other coefficients, on the knots of the fit.
pvgam_ame_oracle <- function(fit, d, vars, w = NULL) {
  ame_oracle(
    identity,
    function(b, nd) {
      fit@coefficients <- b
      as.matrix(VGAM::predict(fit, nd, type = "response"))
    },
    VGAM::coef(fit),
    VGAM::vcov(fit),
    d,
    vars,
    w
  )
}
