# ---------------------------------------------------------------------------
# The robust and cluster-robust variance of a VGAM::vglm() fit
# (.vglm_robust_vcov(), R/regression_frame_vgam.R).
#
# Two references, neither of which reads VGAM: the sandwich of the engine
# that fits the same model, and a likelihood written by hand, its scores and
# its Hessian by numDeriv. The information of spicy is a central difference:
# the gaps measured on Windows go from 1e-9 to 4e-6 (relative), and the
# tolerance is 1e-3 on the widest one. The expected information of VGAM is
# further away than that outside the canonical links, which is tested too.
# The fits are iterated to 1e-12, as the matrix moves by 1e-5 with the
# default tolerance of vglm().
# ---------------------------------------------------------------------------

vr_data <- function(n = 400L) {
  set.seed(27)
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    ex = runif(n, 0.5, 3),
    w = sample(1:3, n, TRUE),
    nt = sample(3:8, n, TRUE),
    cl = sample(1:40, n, TRUE)
  )
  shared <- rnorm(40, 0, 0.5)[d$cl]
  lin <- 0.5 * d$x + c(a = 0, b = 0.5, c = -0.4)[as.character(d$g)] + shared
  first <- function(m) apply(matrix(m, n), 1L, function(v) v[v > 0][1L])
  d$o <- cut(
    lin + rlogis(n),
    c(-Inf, -0.7, 0.8, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$nom <- factor(d$o, ordered = FALSE)
  d$pois <- rpois(n, exp(0.3 + lin))
  d$nb <- rnbinom(n, size = 1.5, mu = exp(0.8 + lin))
  d$pnb <- first(rnbinom(60 * n, size = 2, mu = exp(0.5 + lin)))
  d$zip <- ifelse(runif(n) < 0.3, 0, rpois(n, exp(0.8 + lin)))
  d$s <- rbinom(n, d$nt, plogis(lin + rnorm(n, 0, 0.6)))
  d$f <- d$nt - d$s
  d$tob <- pmax(0, 0.3 + lin + rnorm(n))
  d
}
vr_d <- vr_data()
vr_X <- stats::model.matrix(~ x + g, vr_d)
vr_sl <- c("x", "gb", "gc")

skip_if_no_vr <- function(...) {
  skip_on_cran()
  skip_if_not_installed("VGAM", minimum_version = "1.1-15")
  for (p in c(...)) {
    skip_if_not_installed(p)
  }
}

# VGAM::vglm() iterated to 1e-12, the call evaluated where it is written.
# VGAM announces the half-steps it takes at that precision.
vr_fit <- function(...) {
  cl <- match.call()
  cl[[1L]] <- quote(VGAM::vglm)
  cl$data <- cl$data %||% quote(vr_d)
  cl$control <- quote(VGAM::vglm.control(epsilon = 1e-12, maxit = 100))
  suppressWarnings(eval(cl, parent.frame()))
}

vr_vcov <- function(fit, type = "CR1", cluster = vr_d$cl) {
  compute_model_vcov(
    .as_vglm_view(fit),
    type = type,
    cluster = if (type != "HC0") cluster
  )
}

# The widest gap of an entry of two matrices, relative to the product of the
# standard errors of the reference.
vr_gap <- function(V, R) {
  s <- sqrt(diag(R))
  max(abs(unname(V) - unname(R)) / outer(s, s))
}
vr_expect_same <- function(V, R, label) {
  expect_gt(length(V), 0L)
  expect_identical(dim(V), dim(R))
  expect_lt(vr_gap(V, R), 1e-3, label = label)
}

# The three estimators against sandwich::vcovCL() of the fit `ref`, whose
# coefficients `cols` are, in that order and with the signs `s`, those of the
# vglm fit.
vr_expect_twin <- function(fit, ref, cols, s, label, rows = vr_d$cl) {
  cl <- list(HC0 = seq_along(rows), CR0 = rows, CR1 = rows)
  for (type in names(cl)) {
    R <- sandwich::vcovCL(
      ref,
      cluster = cl[[type]],
      type = "HC0",
      cadjust = type == "CR1"
    )
    vr_expect_same(
      vr_vcov(fit, type),
      outer(s, s) * R[cols, cols],
      paste(label, type)
    )
  }
}

# The three estimators against the likelihood `ll` of each row, a function of
# the coefficients in the order of coef(fit).
vr_expect_hand <- function(fit, ll, label) {
  b <- unname(VGAM::coef(fit))
  G <- numDeriv::jacobian(ll, b)
  # The estimates of VGAM are at the maximum of that likelihood.
  expect_lt(max(abs(colSums(G)) / sqrt(colSums(G^2))), 1e-4, label = label)
  B <- solve(-numDeriv::hessian(function(b) sum(ll(b)), b))
  u <- rowsum(G, vr_d$cl)
  CR0 <- B %*% crossprod(u) %*% B
  k <- nrow(u)
  vr_expect_same(
    vr_vcov(fit, "HC0"),
    B %*% crossprod(G) %*% B,
    paste(label, "HC0")
  )
  vr_expect_same(vr_vcov(fit, "CR0"), CR0, paste(label, "CR0"))
  vr_expect_same(vr_vcov(fit, "CR1"), k / (k - 1) * CR0, paste(label, "CR1"))
}

# ---- Against the engine of the same model -----------------------------------

test_that("cumulative(): the sandwich of clm() and of polr()", {
  skip_if_no_vr("sandwich", "ordinal", "MASS")
  s <- c(1, 1, -1, -1, -1)
  cut <- c("lo|mid", "mid|hi")
  for (link in c("logit", "probit")) {
    fam <- VGAM::cumulative(parallel = TRUE, link = paste0(link, "link"))
    fit <- vr_fit(o ~ x + g, fam)
    ref <- ordinal::clm(o ~ x + g, data = vr_d, link = link)
    vr_expect_twin(fit, ref, c(cut, vr_sl), s, paste("clm", link))
    ref <- MASS::polr(
      o ~ x + g,
      vr_d,
      Hess = TRUE,
      method = c(logit = "logistic", probit = "probit")[[link]],
      control = list(reltol = 1e-14)
    )
    vr_expect_twin(fit, ref, c(cut, vr_sl), s, paste("polr", link))
    fit <- vr_fit(o ~ x + g, fam, weights = w)
    ref <- ordinal::clm(o ~ x + g, data = vr_d, weights = w, link = link)
    vr_expect_twin(fit, ref, c(cut, vr_sl), s, paste("weighted clm", link))
  }
  # The expected information, which vcov() of VGAM takes, is not that of clm().
  B <- VGAM::vcov(fit)
  U <- sandwich::estfun(ref)[, c(cut, vr_sl)] %*% diag(s)
  U <- rowsum(U, vr_d$cl)
  k <- nrow(U)
  R <- vr_vcov(fit)
  expect_gt(vr_gap(k / (k - 1) * B %*% crossprod(U) %*% B, R), 5e-3)
})

test_that("multinomial(): the sandwich of multinom(), weights included", {
  skip_if_no_vr("sandwich", "nnet")
  skip_if_not_installed("sandwich", "3.1-2")
  mn <- function(data) {
    nnet::multinom(
      nom ~ x + g,
      data,
      Hess = TRUE,
      trace = FALSE,
      reltol = 1e-16,
      abstol = 1e-14,
      maxit = 1000
    )
  }
  tm <- c("(Intercept)", vr_sl)
  cols <- as.vector(t(outer(c("mid", "hi"), tm, paste, sep = ":")))
  cols <- as.vector(t(matrix(cols, 4L)))
  fit <- vr_fit(nom ~ x + g, VGAM::multinomial(refLevel = 1))
  vr_expect_twin(fit, mn(vr_d), cols, rep(1, 8L), "multinom")
  # sandwich leaves the weights of a multinom out: each row as many times as
  # its weight, in the cluster of the row.
  long <- vr_d[rep(seq_len(nrow(vr_d)), vr_d$w), ]
  fit <- vr_fit(nom ~ x + g, VGAM::multinomial(refLevel = 1), weights = w)
  R <- sandwich::vcovCL(mn(long), cluster = long$cl, type = "HC0")
  vr_expect_same(vr_vcov(fit), R[cols, cols], "weighted multinom")
})

test_that("poissonff() and binomialff(): the sandwich of glm()", {
  skip_if_no_vr("sandwich")
  tm <- c("(Intercept)", vr_sl)
  gc <- glm.control(1e-14, 100)
  s <- rep(1, 4L)
  vr_expect_twin(
    vr_fit(pois ~ x + g + offset(log(ex)), VGAM::poissonff, weights = w),
    glm(
      pois ~ x + g + offset(log(ex)),
      poisson,
      vr_d,
      weights = w,
      control = gc
    ),
    tm,
    s,
    "poisson"
  )
  vr_expect_twin(
    vr_fit(cbind(s, f) ~ x + g, VGAM::binomialff),
    glm(cbind(s, f) ~ x + g, binomial, vr_d, control = gc),
    tm,
    s,
    "binomial"
  )
})

test_that("tobit(): the sandwich of AER::tobit(), scale included", {
  skip_if_no_vr("sandwich", "AER", "survival")
  ref <- AER::tobit(
    tob ~ x + g,
    data = vr_d,
    control = survival::survreg.control(rel.tolerance = 1e-13, maxiter = 100)
  )
  vr_expect_twin(
    vr_fit(tob ~ x + g, VGAM::tobit(Lower = 0)),
    ref,
    c("(Intercept)", "Log(scale)", vr_sl),
    rep(1, 5L),
    "tobit"
  )
})

test_that("acat() and sratio(): the sandwich of the model rewritten", {
  skip_if_no_vr("sandwich", "nnet")
  skip_if_not_installed("sandwich", "3.1-2")
  # log P(j + 1) / P(j) is the difference of two logits of a multinom().
  ref <- nnet::multinom(
    nom ~ x + g,
    vr_d,
    Hess = TRUE,
    trace = FALSE,
    reltol = 1e-16,
    abstol = 1e-14,
    maxit = 1000
  )
  R <- sandwich::vcovCL(ref, cluster = vr_d$cl, type = "HC0")
  # coef() of the vglm goes by predictor, that of multinom() by category.
  at <- as.vector(t(matrix(1:8, 4L)))
  A <- kronecker(diag(4L), rbind(c(1, 0), c(-1, 1)))
  fit <- vr_fit(o ~ x + g, VGAM::acat)
  vr_expect_same(vr_vcov(fit), A %*% R[at, at] %*% t(A), "acat")

  # P(Y = j | Y >= j): a logistic regression on the rows still at risk.
  y <- as.integer(vr_d$o)
  long <- do.call(
    rbind,
    lapply(1:2, function(j) {
      cbind(vr_d, step = factor(j, 1:2), stop = as.integer(y == j))[y >= j, ]
    })
  )
  ref <- glm(
    stop ~ 0 + step + x + g,
    binomial,
    long,
    control = glm.control(1e-14, 100)
  )
  fit <- vr_fit(o ~ x + g, VGAM::sratio(parallel = TRUE))
  R <- sandwich::vcovCL(ref, cluster = long$cl, type = "HC0")
  vr_expect_same(vr_vcov(fit), R, "sratio")
})

test_that("negbinomial(): the sandwich of glmmTMB, dispersion included", {
  skip_if_no_vr()
  skip_if_not_installed("glmmTMB", "1.1.15")
  ref <- glmmTMB::glmmTMB(nb ~ x + g, vr_d, family = glmmTMB::nbinom2())
  R <- glmmTMB::sandwich(ref, full = TRUE, cluster = factor(vr_d$cl))
  k <- length(unique(vr_d$cl))
  # The intercept, the dispersion, the slopes.
  at <- c(1L, 5L, 2:4)
  fit <- vr_fit(nb ~ x + g, VGAM::negbinomial)
  vr_expect_same(vr_vcov(fit), k / (k - 1) * R[at, at], "nbinom2")
})

# ---- Against a likelihood written by hand -------------------------------------

test_that("the count and beta-binomial families: a likelihood by hand", {
  skip_if_no_vr("numDeriv")
  mu <- function(b) drop(vr_X %*% b[c(1L, 3:5)])
  vr_expect_hand(
    vr_fit(nb ~ x + g, VGAM::negbinomial),
    function(b) {
      dnbinom(vr_d$nb, size = exp(b[2L]), mu = exp(mu(b)), log = TRUE)
    },
    "negbinomial"
  )
  vr_expect_hand(
    vr_fit(pnb ~ x + g, VGAM::posnegbinomial),
    function(b) {
      size <- exp(b[2L])
      m <- exp(mu(b))
      dnbinom(vr_d$pnb, size = size, mu = m, log = TRUE) -
        log1p(-(size / (size + m))^size)
    },
    "posnegbinomial"
  )
  vr_expect_hand(
    vr_fit(cbind(s, f) ~ x + g, VGAM::betabinomial),
    function(b) {
      phi <- exp(-b[2L])
      p <- plogis(mu(b))
      lbeta(vr_d$s + p * phi, vr_d$f + (1 - p) * phi) -
        lbeta(p * phi, (1 - p) * phi)
    },
    "betabinomial"
  )
})

test_that("a partial and a generic model: a likelihood by hand", {
  skip_if_no_vr("numDeriv")
  y <- as.integer(vr_d$o)
  i <- seq_along(y)
  fit <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = FALSE ~ x))
  expect_identical(names(VGAM::coef(fit))[3:4], c("x:1", "x:2"))
  vr_expect_hand(
    fit,
    function(b) {
      eta <- vapply(
        1:2,
        function(j) b[j] + drop(vr_X[, -1L] %*% b[c(2L + j, 5:6)]),
        numeric(length(y))
      )
      P <- cbind(0, plogis(eta), 1)
      log(P[cbind(i, y + 1L)] - P[cbind(i, y)])
    },
    "partial cumulative"
  )
  fit <- vr_fit(zip ~ x, VGAM::zipoisson)
  expect_identical(names(VGAM::coef(fit))[3:4], c("x:1", "x:2"))
  vr_expect_hand(
    fit,
    function(b) {
      p <- plogis(b[1L] + b[3L] * vr_d$x)
      m <- exp(b[2L] + b[4L] * vr_d$x)
      log(p * (vr_d$zip == 0) + (1 - p) * dpois(vr_d$zip, m))
    },
    "zipoisson"
  )
})

test_that("one cluster per row, and the shape of the matrix", {
  skip_if_no_vr()
  fit <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = TRUE))
  n <- nrow(vr_d)
  HC0 <- vr_vcov(fit, "HC0")
  expect_identical(dimnames(HC0), rep(list(names(VGAM::coef(fit))), 2L))
  expect_equal(vr_vcov(fit, "CR0", seq_len(n)), HC0, tolerance = 1e-10)
  expect_equal(
    vr_vcov(fit, "CR1", factor(seq_len(n), levels = 0:n)),
    n / (n - 1) * HC0,
    tolerance = 1e-10
  )
  expect_identical(
    compute_model_vcov(.as_vglm_view(fit)),
    VGAM::vcov(fit)
  )
  # Predictors in units far apart: the unit of `x` changes its rows only.
  big <- transform(vr_d, x = x * 1e6)
  far <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = TRUE), data = big)
  u <- ifelse(names(VGAM::coef(fit)) == "x", 1e-6, 1)
  expect_lt(vr_gap(vr_vcov(far, "HC0"), outer(u, u) * HC0), 1e-3)
})

# ---- The cluster ---------------------------------------------------------------

test_that("a cluster is read on the rows of the fit", {
  skip_if_no_vr("sandwich", "ordinal")
  dm <- vr_d
  dm$x[c(3L, 50L)] <- NA
  keep <- which(dm$ex > 1 & !is.na(dm$x))
  se <- function(cluster, fit) {
    fr <- broom::tidy(table_regression(fit, vcov = "CR1", cluster = cluster))
    fr$std.error[fr$term %in% vr_sl]
  }
  fit <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = TRUE), data = dm)
  want <- se(dm$cl[-c(3L, 50L)], fit)
  expect_length(want, 3L)
  expect_equal(se(~cl, fit), want, tolerance = 1e-12)
  expect_equal(se("cl", fit), want, tolerance = 1e-12)
  expect_equal(se(dm$cl, fit), want, tolerance = 1e-12)
  fit <- vr_fit(
    o ~ x + g,
    VGAM::cumulative(parallel = TRUE),
    data = dm,
    subset = ex > 1
  )
  ref <- ordinal::clm(o ~ x + g, data = dm, subset = ex > 1)
  R <- sandwich::vcovCL(ref, cluster = dm$cl[keep], type = "HC0")
  expect_lt(max(abs(se(~cl, fit) / sqrt(diag(R))[vr_sl] - 1)), 1e-3)
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = dm$cl),
    "requires length",
    class = "spicy_invalid_input"
  )
})

test_that("a cluster that gives no variance is refused", {
  skip_if_no_vr()
  fit <- vr_fit(pois ~ x, VGAM::poissonff)
  n <- nrow(vr_d)
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = rep(1, n)),
    "needs at least two clusters",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "CR0", cluster = c(NA, vr_d$cl[-1L])),
    "missing value",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "CR1"),
    "no cluster is supplied",
    class = "spicy_invalid_input"
  )
  # The internal route.
  expect_error(
    vr_vcov(fit, "CR1", rep(1, n)),
    "needs at least two clusters",
    class = "spicy_invalid_input"
  )
  expect_error(
    vr_vcov(fit, "CR1", NULL),
    "requires `cluster`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "CR1", cluster = ~ cl + g),
    "two-way clustering",
    class = "spicy_invalid_input"
  )
})

# ---- What is refused -------------------------------------------------------------

test_that("each value without an estimator is refused with its reason", {
  skip_if_no_vr()
  fit <- vr_fit(o ~ x, VGAM::cumulative(parallel = TRUE))
  why <- c(
    HC1 = "a factor defined for a model with one equation",
    HC2 = "corrects each residual by its leverage",
    HC3 = "corrects each residual by its leverage",
    HC4 = "corrects each residual by its leverage",
    HC5 = "corrects each residual by its leverage",
    CR2 = "corrects each residual by its leverage",
    CR3 = "corrects each residual by its leverage",
    CR1S = "is the scaling of a linear regression",
    bootstrap = "The resamplers refit `lm()` and `glm()` models only",
    jackknife = "The resamplers refit `lm()` and `glm()` models only",
    nid = "This class supports: classical, HC0, CR0, CR1."
  )
  for (v in names(why)) {
    expect_error(
      table_regression(
        fit,
        vcov = v,
        cluster = if (startsWith(v, "CR")) vr_d$cl
      ),
      why[[v]],
      fixed = TRUE,
      class = "spicy_unsupported_vcov",
      label = v
    )
    # The internal route has the same refusal.
    expect_error(
      vr_vcov(fit, v),
      why[[v]],
      fixed = TRUE,
      class = "spicy_unsupported_vcov",
      label = v
    )
  }
  sm.os <- VGAM::sm.os
  fit <- VGAM::vgam(pois ~ sm.os(x) + ex, VGAM::poissonff, vr_d)
  for (v in c("HC0", "CR1")) {
    expect_error(
      table_regression(fit, vcov = v, cluster = if (v == "CR1") vr_d$cl),
      "The smooth terms of `vgam()` are penalized",
      fixed = TRUE,
      class = "spicy_unsupported_vcov"
    )
  }
})

test_that("a fit whose sandwich is not one is refused", {
  skip_if_no_vr()
  refused <- function(fit, why) {
    expect_error(
      table_regression(fit, vcov = "HC0"),
      why,
      fixed = TRUE,
      class = "spicy_unsupported_vcov"
    )
  }
  # Two iterations: the estimates are not at the maximum yet.
  short <- suppressWarnings(
    VGAM::vglm(nb ~ x + g, VGAM::negbinomial, vr_d, maxit = 1)
  )
  expect_error(
    suppressWarnings(vr_vcov(short, "HC0")),
    "The scores of the fit do not sum to 0",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  # At the default tolerance, a fit passes.
  expect_gt(min(diag(vr_vcov(VGAM::vglm(zip ~ x, VGAM::zipoisson, vr_d)))), 0)
  refused(
    suppressWarnings(VGAM::vglm(tob ~ x, VGAM::laplace, vr_d)),
    "The likelihood of the `laplace` family is not regular"
  )
  for (arg in c("y.arg", "x.arg")) {
    fit <- do.call(
      VGAM::vglm,
      c(
        list(pois ~ x, VGAM::poissonff, data = quote(vr_d)),
        stats::setNames(list(FALSE), arg)
      )
    )
    expect_s3_class(table_regression(fit), "spicy_regression_table")
    refused(fit, "does not hold its response or its design matrix")
  }
  fit <- vr_fit(pois ~ x, VGAM::poissonff)
  for (I in list(
    diag(c(1, -1)),
    diag(c(1, NaN)),
    matrix(1, 2L, 2L),
    matrix(c(1, 2, 2, 1), 2L)
  )) {
    local_mocked_bindings(.vglm_information = function(s4, X) I)
    refused(fit, "The observed information of the coefficients is not positive")
  }
  # An information that is not symmetric is that of no likelihood.
  local_mocked_bindings(
    .vglm_information = function(s4, X) rbind(c(1, 0.1), c(0, 1))
  )
  refused(fit, "The observed information of the coefficients is not positive")
})

test_that("a profile interval without the response is refused", {
  skip_if_no_vr()
  fit <- VGAM::vglm(pois ~ x, VGAM::poissonff, vr_d, y.arg = FALSE)
  expect_error(
    table_regression(fit, ci_method = "profile"),
    "The fit does not hold its response (`y.arg = FALSE`).",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

# ---- In the table -------------------------------------------------------------------

test_that("every row takes its standard error from the matrix, tested on z", {
  skip_if_no_vr()
  fits <- list(
    ordinal = vr_fit(o ~ x + g, VGAM::cumulative(parallel = FALSE ~ x)),
    multinomial = vr_fit(nom ~ x + g, VGAM::multinomial),
    generic = vr_fit(nb ~ x + g, VGAM::negbinomial(zero = NULL))
  )
  for (k in names(fits)) {
    fit <- .as_vglm_view(fits[[k]])
    fr <- as_regression_frame(fit, vcov = "CR0", cluster = vr_d$cl)
    cols <- c("estimate", "std_error", "statistic", "p_value", "df")
    co <- fr$coefs[!fr$coefs$is_ref, ]
    expect_identical(unique(co$test_type), "z", label = k)
    rows <- rbind(fr$info$extras$thresholds[cols], co[cols])
    b <- VGAM::coef(fits[[k]])
    se <- sqrt(diag(vr_vcov(fits[[k]], "CR0")))
    i <- match(round(rows$estimate, 8), round(unname(b), 8))
    expect_setequal(i, seq_along(b))
    expect_equal(rows$std_error, unname(se)[i], tolerance = 1e-10, label = k)
    expect_equal(rows$statistic, unname(b / se)[i], tolerance = 1e-10)
    expect_equal(
      rows$p_value,
      2 * pnorm(-abs(unname(b / se)[i])),
      tolerance = 1e-10
    )
    expect_equal(co$ci_upper, co$estimate + qnorm(0.975) * co$std_error)
    expect_identical(fr$info$vcov_kind, "CR0")
  }
  # exp(B): the delta method on the robust standard error.
  fr <- as_regression_frame(
    .as_vglm_view(fits$generic),
    vcov = "CR0",
    cluster = vr_d$cl,
    exponentiate = TRUE
  )
  ex <- fr$coefs[!fr$coefs$is_ref, ]
  expect_gt(nrow(ex), 0L)
  expect_equal(ex$std_error, exp(co$estimate) * co$std_error)
  expect_equal(ex$ci_lower, exp(co$ci_lower))
})

test_that("the note names the estimator and the clusters", {
  skip_if_no_vr()
  d <- vr_d
  d$region <- d$cl
  fit <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = TRUE), data = d)
  note <- function(...) {
    tbl <- table_regression(fit, ...)
    gsub("[\u00a0\u202f]", " ", paste(attr(tbl, "note"), collapse = " "))
  }
  expect_match(
    note(vcov = "CR1", cluster = ~region),
    "Std. errors: cluster-robust (CR1), clusters by region.",
    fixed = TRUE
  )
  expect_match(
    note(vcov = "HC0"),
    "Std. errors: heteroskedasticity-robust (HC0).",
    fixed = TRUE
  )
  expect_match(
    note(vcov = "CR0", cluster = "region", df = "clusters"),
    "t distribution with G \u2212 1 = 39 df",
    fixed = TRUE
  )
  # The robust variance takes precedence over the profile, and says so.
  expect_warning(
    txt <- note(vcov = "HC0", ci_method = "profile"),
    "is ignored under a robust",
    fixed = TRUE
  )
  expect_no_match(txt, "rofile", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    note(vcov = "CR1", cluster = ~region),
    "robustes aux grappes (CR1), grappes d\u00e9finies par region.",
    fixed = TRUE
  )
})

test_that("a vglm and a polr of the same model have the same table", {
  skip_if_no_vr("MASS", "sandwich")
  fam <- VGAM::cumulative(parallel = TRUE, reverse = TRUE)
  v <- vr_fit(o ~ x + g, fam)
  p <- MASS::polr(o ~ x + g, vr_d, Hess = TRUE, control = list(reltol = 1e-14))
  tbl <- table_regression(list(p = p, v = v), vcov = "CR1", cluster = ~cl)
  td <- broom::tidy(tbl)
  td <- td[!is.na(td$std.error), ]
  a <- td[td$model_id == "p", ]
  b <- td[td$model_id == "v", ]
  expect_identical(nrow(a), 5L)
  expect_identical(a$term, b$term)
  expect_lt(max(abs(b$std.error / a$std.error - 1)), 1e-3)
  expect_s3_class(plot(tbl), "ggplot")

  # Nested: the Wald test of the added coefficients on that matrix.
  change <- function(m0, m1) {
    g <- broom::glance(table_regression(
      list(m0, m1),
      vcov = "CR1",
      cluster = ~cl,
      nested = TRUE
    ))
    unlist(g[2L, grep("wald", names(g))])
  }
  p0 <- MASS::polr(o ~ x, vr_d, Hess = TRUE, control = list(reltol = 1e-14))
  got <- change(vr_fit(o ~ x, fam), v)
  want <- change(p0, p)
  expect_gt(length(want), 0L)
  expect_equal(got, want, tolerance = 1e-3)
  V <- vr_vcov(v)[4:5, 4:5]
  beta <- VGAM::coef(v)[4:5]
  W <- sum(beta * solve(V, beta))
  expect_true(any(abs(got - W) < 1e-8 * W))
})

test_that("the AME take the robust matrix", {
  skip_if_no_vr("MASS", "sandwich", "numDeriv")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  ame <- function(fit, type = "CR1") {
    fr <- broom::tidy(table_regression(
      fit,
      vcov = type,
      cluster = if (type != "HC0") ~cl,
      show_columns = c("b", "ame", "ame_se")
    ))
    fr <- fr[fr$estimate_type == "ame" & !is.na(fr$std.error), ]
    # A multinomial row has its category in front of the term.
    term <- sub("^.*: ", "", fr$term)
    stats::setNames(fr$std.error, paste(term, fr$outcome_level, sep = "|"))
  }
  same <- function(a, b) {
    expect_gt(length(b), 0L)
    expect_setequal(names(a), names(b))
    expect_lt(max(abs(a[names(b)] / b - 1)), 1e-3)
  }
  v <- vr_fit(o ~ x + g, VGAM::cumulative(parallel = TRUE))
  p <- MASS::polr(o ~ x + g, vr_d, Hess = TRUE, control = list(reltol = 1e-14))
  same(ame(v), ame(p))
  # The hand oracle of the AME, on the robust matrix.
  hand <- function(fit, type, lev = NULL, ...) {
    or <- vglm_ame_oracle(
      fit,
      vr_d,
      ~ x + g,
      c("x", "g"),
      lev,
      ...,
      V = vr_vcov(fit, type)
    )
    stats::setNames(or$se, or$key)
  }
  lev <- levels(vr_d$o)
  same(ame(v, "HC0"), hand(v, "HC0", lev))
  m <- vr_fit(nom ~ x + g, VGAM::multinomial, weights = w)
  same(ame(m), hand(m, "CR1", lev, w = vr_d$w))
  nb <- vr_fit(nb ~ x + g, VGAM::negbinomial)
  same(ame(nb), hand(nb, "CR1"))
})
