# C2 increment 4: cluster-/heteroskedasticity-robust SEs for the ML-estimated
# "GLM-family" classes that route through sandwich::vcovCL (Wald z):
#   * gam / bam (mgcv)        -> sandwich::vcovCL on spicy's score and
#                                 penalized bread (R/vcov_mgcv.R)
#   * polr (MASS) / clm       -> sandwich::vcovCL (slopes AND the
#                                 Thresholds block, from the same
#                                 full-model matrix)
#   * betareg                 -> sandwich::vcovCL (mean component; phi in extras)
#   * mlogit                  -> sandwich::vcovCL; HC* refused (vcovHC
#                                 mis-scales the per-choice-situation meat)
#   * svyglm (survey)         -> classical only (design-native variance)
# Each is cross-validated against its oracle to ~machine precision. vcovCL()
# computes the plain cluster sandwich for these classes, CR0 and CR1: CR2,
# CR3, HC* and the lm/glm resamplers are refused.

b_rows <- function(fr) {
  fr$coefs[fr$coefs$estimate_type == "B" & !(fr$coefs$is_ref %in% TRUE), ]
}

# One data set for the CR0 tests, 25 clusters.
cr0_data <- function(n = 300L) {
  withr::with_seed(4L, {
    d <- data.frame(
      x = stats::rnorm(n),
      z = stats::rnorm(n),
      f = factor(sample(c("a", "b", "c"), n, TRUE)),
      o = stats::runif(n, -0.5, 0.5),
      w = sample(1:3, n, TRUE),
      id = sample(25L, n, TRUE)
    )
    u <- stats::rnorm(25L, sd = 0.7)[d$id]
    mu <- stats::plogis(0.5 * d$x + u)
    d$p <- pmin(pmax(stats::rbeta(n, 6 * mu, 6 * (1 - mu)), 1e-3), 1 - 1e-3)
    d$cnt <- stats::rpois(n, exp(0.6 + 0.3 * d$x + u)) *
      stats::rbinom(n, 1L, 0.7)
    d$g <- d$x + sin(d$z) + u + stats::rnorm(n)
    d$time <- stats::rweibull(n, 1.4, exp(1 + 0.3 * d$x + u))
    d$ev <- stats::rbinom(n, 1L, 0.8)
    d$m <- factor(ifelse(
      stats::runif(n) < stats::plogis(d$x + u),
      "A",
      sample(c("B", "C"), n, TRUE)
    ))
    d
  })
}

# CR0 against `D M D`, D the variance the table reads and M from the scores of
# the log-likelihood `ll` by observation, differentiated numerically and summed
# by cluster; CR1 = G / (G - 1) CR0. Every cell.
expect_cr0_hand <- function(fit, ll, theta, cluster) {
  expect_equal(sum(ll(theta)), as.numeric(logLik(fit)), tolerance = 1e-8)
  u <- rowsum(numDeriv::jacobian(ll, theta), cluster)
  D <- unname(as.matrix(.fit_vcov(fit)))
  ref <- D %*% crossprod(u) %*% D
  V <- unname(compute_model_vcov(fit, "CR0", cluster))
  scale <- sqrt(outer(diag(ref), diag(ref)))
  expect_lt(max(abs(V - ref) / scale), 1e-3)
  G <- length(unique(cluster))
  expect_equal(
    unname(compute_model_vcov(fit, "CR1", cluster)),
    V * G / (G - 1),
    tolerance = 1e-12
  )
}

## ---- gam ------------------------------------------------------------------

test_that("gam CR1 matches sandwich::vcovCL of the same glm (Wald z)", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("sandwich")
  set.seed(1)
  d <- data.frame(
    y = rnorm(200),
    x1 = rnorm(200),
    x2 = rnorm(200),
    g = factor(sample(12, 200, TRUE))
  )
  m <- mgcv::gam(y ~ x1 + x2, data = d)
  fr <- as_regression_frame(m, vcov = "CR1", cluster = d$g, cluster_name = "g")
  b <- b_rows(fr)
  # The glm is the oracle: sandwich::vcovCL() on the gaussian gam itself
  # is deflated by the dispersion squared (test-vcov_mgcv.R).
  m_glm <- stats::glm(y ~ x1 + x2, data = d)
  orc <- sqrt(diag(sandwich::vcovCL(m_glm, cluster = d$g)))[b$term]
  expect_equal(unname(b$std_error), unname(orc), tolerance = 1e-7)
  expect_true(all(b$test_type == "z"))
  expect_identical(fr$info$vcov_label, "cluster-robust (CR1), clusters by g")
})

test_that("the CR0 and CR1 of a gam are those of the same linear fit", {
  skip_if_not_installed("mgcv")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  set.seed(1)
  d <- data.frame(
    y = rnorm(200),
    x1 = rnorm(200),
    g = factor(sample(12, 200, TRUE))
  )
  se <- function(fit, v) {
    b <- b_rows(as_regression_frame(fit, vcov = v, cluster = d$g))
    stats::setNames(b$std_error, b$term)
  }
  m_gam <- mgcv::gam(y ~ x1, data = d)
  m_lm <- stats::lm(y ~ x1, data = d)
  # The other tokens are refused, not mapped.
  for (v in c("CR2", "CR3")) {
    expect_error(se(m_gam, v), class = "spicy_unsupported_vcov")
  }
  # CR1 has G / (G - 1), CR0 leaves the factor out.
  expect_equal(se(m_gam, "CR0"), se(m_lm, "CR0"), tolerance = 1e-8)
  expect_equal(se(m_gam, "CR1"), se(m_lm, "CR1"), tolerance = 1e-8)
  n_g <- nlevels(d$g)
  expect_equal(
    se(m_gam, "CR1"),
    se(m_lm, "CR0") * sqrt(n_g / (n_g - 1)),
    tolerance = 1e-8
  )
})

test_that("gam HC* and bootstrap are refused", {
  skip_if_not_installed("mgcv")
  set.seed(1)
  d <- data.frame(y = rnorm(120), x1 = rnorm(120))
  m <- mgcv::gam(y ~ x1, data = d)
  expect_error(
    table_regression(m, vcov = "HC3", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(m, vcov = "bootstrap", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
})

## ---- polr -----------------------------------------------------------------

test_that("polr CR1 matches sandwich::vcovCL on the slope block", {
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  set.seed(2)
  d <- data.frame(
    y = factor(sample(1:3, 240, TRUE), ordered = TRUE),
    x1 = rnorm(240),
    x2 = rnorm(240),
    g = factor(sample(15, 240, TRUE))
  )
  m <- MASS::polr(y ~ x1 + x2, data = d, Hess = TRUE)
  fr <- as_regression_frame(m, vcov = "CR1", cluster = d$g, cluster_name = "g")
  b <- b_rows(fr)
  own <- sqrt(diag(own_vcovCL(m, d$g)))
  orc_full <- sqrt(diag(sandwich::vcovCL(m, cluster = d$g)))
  expect_equal(unname(b$std_error), unname(own[b$term]), tolerance = 1e-10)
  expect_equal(unname(b$std_error), unname(orc_full[b$term]), tolerance = 1e-3)
  expect_true(all(b$test_type == "z"))
  expect_identical(fr$info$vcov_label, "cluster-robust (CR1), clusters by g")
  # The Thresholds block follows the same cluster sandwich (mislabel
  # fix): its SEs come from the zeta rows of the SAME full matrix, not
  # the classical vcov the footer would then misdescribe.
  thr <- fr$info$extras$thresholds
  expect_equal(unname(thr$std_error), unname(own[thr$term]), tolerance = 1e-10)
  expect_equal(
    unname(thr$std_error),
    unname(orc_full[thr$term]),
    tolerance = 1e-3
  )
  thr0 <- as_regression_frame(m)$info$extras$thresholds
  expect_false(isTRUE(all.equal(thr$std_error, thr0$std_error)))
})

# Phase 3 matrix – vignettes-news:ordinal-cluster-consistent (lot T4)

test_that("polr and clm refuse HC* and the resamplers with spicy_unsupported_vcov", {
  skip_if_not_installed("MASS")
  set.seed(2)
  d <- data.frame(
    y = factor(sample(1:3, 150, TRUE), ordered = TRUE),
    x1 = rnorm(150)
  )
  m <- MASS::polr(y ~ x1, data = d, Hess = TRUE)
  expect_error(
    table_regression(m, vcov = "HC3", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(m, vcov = "bootstrap", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(m, vcov = "jackknife", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  skip_if_not_installed("ordinal")
  mc <- ordinal::clm(y ~ x1, data = d)
  expect_error(
    table_regression(mc, vcov = "HC1", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(mc, vcov = "bootstrap", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
})


## ---- clm ------------------------------------------------------------------

test_that("clm CR1 matches sandwich::vcovCL (thresholds before slopes)", {
  skip_if_not_installed("ordinal")
  skip_if_not_installed("sandwich")
  set.seed(5)
  d <- data.frame(
    y = factor(sample(1:3, 200, TRUE), ordered = TRUE),
    x1 = rnorm(200),
    x2 = rnorm(200),
    g = factor(sample(12, 200, TRUE))
  )
  m <- ordinal::clm(y ~ x1 + x2, data = d)
  fr <- as_regression_frame(m, vcov = "CR1", cluster = d$g, cluster_name = "g")
  b <- b_rows(fr)
  orc_full <- sqrt(diag(sandwich::vcovCL(m, cluster = d$g)))
  expect_equal(unname(b$std_error), unname(orc_full[b$term]), tolerance = 1e-7)
  expect_identical(fr$info$vcov_label, "cluster-robust (CR1), clusters by g")
  # Thresholds (alpha, BEFORE the slopes in coef(clm)) follow the same
  # cluster sandwich -- mislabel fix, mirroring the polr assertion.
  thr <- fr$info$extras$thresholds
  expect_equal(
    unname(thr$std_error),
    unname(orc_full[thr$term]),
    tolerance = 1e-7
  )
  thr0 <- as_regression_frame(m)$info$extras$thresholds
  expect_false(isTRUE(all.equal(thr$std_error, thr0$std_error)))
})

# The scores of a clm with a scale (scale = ~) or nominal (nominal = ~,
# partial-PO) part are formed in .cumulative_estfun(); their values are checked
# in test-robust_vcov_hc0.R.
test_that("a clm with a scale or nominal part takes HC0, CR0 and CR1", {
  skip_if_not_installed("ordinal")
  set.seed(13)
  d <- data.frame(
    y = factor(sample(1:3, 200, TRUE), ordered = TRUE),
    x = rnorm(200),
    g = factor(sample(3, 200, TRUE)),
    id = rep(1:40, 5)
  )
  m_scale <- ordinal::clm(y ~ x, scale = ~g, data = d)
  m_nom <- ordinal::clm(y ~ x, nominal = ~g, data = d)
  m_plain <- ordinal::clm(y ~ x, data = d)

  for (m in list(m_scale, m_nom, m_plain)) {
    expect_identical(
      .robust_vcov_support(m),
      c("classical", "HC0", "CR0", "CR1")
    )
    expect_s3_class(
      table_regression(m, vcov = "CR1", cluster = d$id, output = "data.frame"),
      "data.frame"
    )
  }
  # The classical/default path still works for a SCALE fit (location
  # coefficients remain a single shared block).
  expect_s3_class(
    table_regression(m_scale, output = "data.frame"),
    "data.frame"
  )
  # A NOMINAL (partial-proportional-odds) fit IS tabulated: its non-proportional
  # terms render as a "Non-proportional effects" block (one coefficient per
  # cut-point).
  np <- table_regression(m_nom, output = "data.frame")
  expect_s3_class(np, "data.frame")
  expect_true(any(grepl("Non-proportional", np$variable)))
})

## ---- betareg --------------------------------------------------------------

test_that("betareg CR1 matches sandwich::vcovCL on the mean block", {
  skip_if_not_installed("betareg")
  skip_if_not_installed("sandwich")
  set.seed(3)
  n <- 200
  mu <- plogis(0.3 + 0.5 * rnorm(n))
  y <- rbeta(n, mu * 12, (1 - mu) * 12)
  y <- pmin(pmax(y, 1e-4), 1 - 1e-4)
  d <- data.frame(
    y = y,
    x1 = rnorm(n),
    x2 = rnorm(n),
    g = factor(sample(14, n, TRUE))
  )
  m <- betareg::betareg(y ~ x1 + x2, data = d)
  fr <- as_regression_frame(m, vcov = "CR1", cluster = d$g, cluster_name = "g")
  b <- b_rows(fr)
  orc <- sqrt(diag(sandwich::vcovCL(m, cluster = d$g)))[b$term]
  expect_equal(unname(b$std_error), unname(orc), tolerance = 1e-7)
  expect_identical(fr$info$vcov_label, "cluster-robust (CR1), clusters by g")
})

test_that("CR0 of a betareg is the sandwich of its scores by cluster", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  skip_if_not_installed("numDeriv")
  d <- cr0_data()
  fit <- betareg::betareg(p ~ x + f + offset(o) | z, data = d, weights = w)
  X <- stats::model.matrix(~ x + f, d)
  Z <- stats::model.matrix(~z, d)
  ll <- function(t) {
    mu <- stats::plogis(drop(X %*% t[1:4]) + d$o)
    phi <- exp(drop(Z %*% t[5:6]))
    d$w * stats::dbeta(d$p, mu * phi, (1 - mu) * phi, log = TRUE)
  }
  expect_cr0_hand(fit, ll, unname(stats::coef(fit)), d$id)
})

## ---- mlogit ---------------------------------------------------------------

test_that("mlogit CR1 (vcovCL) matches its oracle; HC* is refused", {
  skip_if_not_installed("mlogit")
  skip_if_not_installed("sandwich")
  data("Fishing", package = "mlogit", envir = environment())
  fd <- mlogit::mlogit.data(
    Fishing,
    varying = 2:9,
    shape = "wide",
    choice = "mode"
  )
  m <- mlogit::mlogit(mode ~ price + catch, data = fd)
  # mlogit's estfun() is at the choice-situation level: cluster length must
  # match that, NOT the long-format row count.
  n_sit <- nrow(sandwich::estfun(m))
  set.seed(7)
  clus <- sample(40, n_sit, TRUE)

  fr_cr <- as_regression_frame(
    m,
    vcov = "CR1",
    cluster = clus,
    cluster_name = "id"
  )
  b_cr <- b_rows(fr_cr)
  orc_cr <- sqrt(diag(sandwich::vcovCL(m, cluster = clus)))[b_cr$term]
  expect_equal(unname(b_cr$std_error), unname(orc_cr), tolerance = 1e-7)
  expect_identical(
    fr_cr$info$vcov_label,
    "cluster-robust (CR1), clusters by id"
  )

  # HC* is refused: sandwich::vcovHC() mis-scales the meat for mlogit (it
  # divides by nobs() = long-format rows while estfun() has one row per
  # choice situation, deflating SEs by ~sqrt(J); HC1-HC5 silently equal
  # HC0 without a hatvalues method). Both the frame method and the
  # orchestrator gate refuse rather than report wrong numbers.
  expect_error(
    as_regression_frame(m, vcov = "HC3"),
    "`vcov = \"CR0\"` or `\"CR1\"`",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(m, vcov = "HC3"),
    class = "spicy_unsupported_vcov"
  )
  err <- tryCatch(table_regression(m, vcov = "HC0"), error = function(e) e)
  expect_s3_class(err, "spicy_unsupported_vcov")
  expect_match(
    conditionMessage(err),
    "Cluster-robust \"CR0\" and \"CR1\" with `cluster` are supported",
    fixed = TRUE
  )
})

test_that("CR0 of an mlogit is the sandwich of its scores by cluster", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  skip_if_not_installed("numDeriv")
  d <- cr0_data()
  long <- mlogit::dfidx(d, shape = "wide", choice = "m")
  fit <- mlogit::mlogit(m ~ 0 | x + f, data = long)
  X <- stats::model.matrix(~ x + f, d)
  y <- as.integer(d$m)
  # mlogit orders its coefficients by predictor, then alternative.
  ll <- function(t) {
    eta <- cbind(0, X %*% matrix(t, 4L, 2L, byrow = TRUE))
    eta[cbind(seq_along(y), y)] - log(rowSums(exp(eta)))
  }
  expect_cr0_hand(fit, ll, unname(stats::coef(fit)), d$id)
})

test_that("mlogit n counts choice situations, not long-format rows", {
  skip_if_not_installed("mlogit")
  data("Fishing", package = "mlogit", envir = environment())
  fd <- mlogit::mlogit.data(
    Fishing,
    varying = 2:9,
    shape = "wide",
    choice = "mode"
  )
  m <- mlogit::mlogit(mode ~ price + catch, data = fd)
  fr <- as_regression_frame(m)
  # 1182 choice situations (rows of the wide Fishing data); stats::nobs()
  # returns the long-format count (1182 x 4 alternatives = 4728), which
  # overstates the sample.
  expect_identical(fr$info$n_obs, nrow(Fishing))
  expect_identical(fr$info$fit_stats$nobs, nrow(Fishing))
  expect_lt(fr$info$n_obs, as.integer(stats::nobs(m)))
})

test_that("mlogit cluster at the wrong (long-format) length errors clearly", {
  skip_if_not_installed("mlogit")
  skip_if_not_installed("sandwich")
  data("Fishing", package = "mlogit", envir = environment())
  fd <- mlogit::mlogit.data(
    Fishing,
    varying = 2:9,
    shape = "wide",
    choice = "mode"
  )
  m <- mlogit::mlogit(mode ~ price + catch, data = fd)
  # A long-format cluster (one per alternative-row) is the natural user mistake.
  bad <- rep(1L, nrow(fd))
  expect_error(
    as_regression_frame(m, vcov = "CR1", cluster = bad),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(m, vcov = "CR1", cluster = bad, output = "data.frame"),
    class = "spicy_invalid_input"
  )
})

## ---- svyglm ---------------------------------------------------------------

test_that("svyglm CR* is refused with the design-native message", {
  # clubSandwich has no vcovCR.svyglm: the call silently dispatches to
  # vcovCR.glm, which ignores the survey design (strata, FPC, calibration).
  # The design-based Taylor variance IS the robust variance; clustering
  # belongs in svydesign(ids = ...), so CR* is refused up front.
  skip_if_not_installed("survey")
  data("api", package = "survey", envir = environment())
  apiclus1 <- get("apiclus1", envir = environment())
  dclus <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1)
  m <- survey::svyglm(api00 ~ ell + meals, design = dclus)
  err <- expect_error(
    table_regression(
      m,
      vcov = "CR2",
      cluster = apiclus1$dnum,
      output = "data.frame"
    ),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(err), "svydesign", fixed = TRUE)
})

test_that("svyglm default (survey-Taylor) is the design-based SE, untouched", {
  skip_if_not_installed("survey")
  data("api", package = "survey", envir = environment())
  apiclus1 <- get("apiclus1", envir = environment())
  dclus <- survey::svydesign(id = ~dnum, weights = ~pw, data = apiclus1)
  m <- survey::svyglm(api00 ~ ell, design = dclus)
  fr <- as_regression_frame(m) # vcov defaults to "survey-Taylor"
  b <- b_rows(fr)
  orc <- sqrt(diag(stats::vcov(m)))[b$term]
  expect_equal(unname(b$std_error), unname(orc), tolerance = 1e-9)
})

## ---- multinom (CR* via sandwich >= 3.1-2) ----------------------------------

test_that("multinom CR1 computes identically for all three cluster forms", {
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich")
  # sandwich 3.1-2 added estfun.multinom(), so CR1 now COMPUTES where it
  # used to refuse. The three cluster forms still exercise the
  # resolution paths that once crashed on if(NA) for a variable outside
  # the model formula (nnet registers no nobs.multinom); all three must
  # agree with the sandwich::vcovCL oracle on real data.
  fit <- nnet::multinom(
    employment_status ~ age + sex + education,
    data = sochealth,
    trace = FALSE
  )
  orc <- sqrt(diag(sandwich::vcovCL(fit, cluster = sochealth$region)))
  for (cl in list(~region, "region", sochealth$region)) {
    td <- broom::tidy(table_regression(fit, vcov = "CR1", cluster = cl))
    # tidy() already drops the NA-estimate reference rows.
    bb <- td[td$estimate_type == "B" & !is.na(td$std.error), ]
    vc_key <- sub(": ", ":", bb$term, fixed = TRUE)
    expect_true(all(vc_key %in% names(orc)))
    expect_equal(unname(bb$std.error), unname(orc[vc_key]), tolerance = 1e-8)
  }
  # HC3 stays refused (no leverage for several linear predictors).
  expect_error(
    table_regression(fit, vcov = "HC3"),
    class = "spicy_unsupported_vcov"
  )
})

## ---- zeroinfl / hurdle formula cluster --------------------------------------

test_that("zeroinfl and hurdle accept a formula cluster outside the formula", {
  skip_if_not_installed("pscl")
  skip_if_not_installed("sandwich")
  # Regression guard: stats::nobs() errors for pscl fits, and the cluster
  # lookup's na.action subsetting used to crash on if(NA) for a formula or
  # string cluster. These classes DO support CR1, so the request must
  # compute -- not crash.
  data("bioChemists", package = "pscl", envir = environment())
  d <- get("bioChemists", envir = environment())
  set.seed(1)
  d$dept <- factor(sample(1:15, nrow(d), TRUE))
  zi <- pscl::zeroinfl(art ~ fem + ment | ment, data = d)
  hd <- pscl::hurdle(art ~ fem + ment | ment, data = d)
  for (m in list(zi, hd)) {
    fr_cl <- as_regression_frame(
      m,
      vcov = "CR1",
      cluster = d$dept,
      cluster_name = "dept"
    )
    tab <- table_regression(
      m,
      vcov = "CR1",
      cluster = ~dept,
      output = "data.frame"
    )
    expect_s3_class(tab, "data.frame")
    fr0 <- as_regression_frame(m)
    b_r <- b_rows(fr_cl)
    b_0 <- b_rows(fr0)
    # Robust SEs actually differ from classical (the sandwich was applied).
    expect_false(isTRUE(all.equal(b_r$std_error, b_0$std_error)))
    # The frame's main block strips pscl's "count_" prefix from the terms.
    key <- paste0("count_", b_r$term)
    own <- sqrt(diag(own_vcovCL(m, d$dept)))[key]
    orc <- sqrt(diag(sandwich::vcovCL(m, cluster = d$dept)))[key]
    expect_equal(unname(b_r$std_error), unname(own), tolerance = 1e-10)
    expect_equal(unname(b_r$std_error), unname(orc), tolerance = 1e-3)
  }
})

## ---- zeroinfl / hurdle: negative-binomial fits ------------------------------

test_that("negative-binomial pscl fits refuse the sandwich; the others keep CR0 and CR1", {
  skip_if_not_installed("pscl")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("numDeriv")
  # sandwich's estfun() for zeroinfl / hurdle leaves out the score of
  # log(theta) while the bread is the coefficient block of the full
  # inverse Hessian: it is not the full sandwich of a negbin fit.
  data("bioChemists", package = "pscl", envir = environment())
  d <- get("bioChemists", envir = environment())
  set.seed(2)
  d$lab <- factor(sample(1:40, nrow(d), TRUE))
  negbin <- list(
    zeroinfl = pscl::zeroinfl(
      art ~ fem + ment | ment,
      data = d,
      dist = "negbin"
    ),
    hurdle = pscl::hurdle(art ~ fem + ment | ment, data = d, dist = "negbin"),
    hurdle_zero = pscl::hurdle(
      art ~ fem + ment | ment,
      data = d,
      zero.dist = "negbin"
    )
  )
  for (nm in names(negbin)) {
    m <- negbin[[nm]]
    # Only the zero hurdle negbin: glmmTMB has no such zero part, and the
    # message points to the binomial zero hurdle instead.
    zero_only <- identical(nm, "hurdle_zero")
    hint <- if (zero_only) "zero.dist = \"binomial\"" else "glmmTMB"
    expect_identical(spicy:::.robust_vcov_support(m), "classical", info = nm)
    for (v in c("CR0", "CR1", "HC3")) {
      err <- expect_error(
        table_regression(m, vcov = v, cluster = ~lab),
        class = "spicy_unsupported_vcov"
      )
      expect_match(conditionMessage(err), "score of theta", fixed = TRUE)
      expect_match(conditionMessage(err), hint, fixed = TRUE)
      expect_identical(
        grepl("glmmTMB", conditionMessage(err), fixed = TRUE),
        !zero_only,
        info = nm
      )
      expect_identical(
        grepl("negative-binomial zero hurdle", conditionMessage(err)),
        zero_only,
        info = nm
      )
    }
    expect_identical(rlang::call_name(conditionCall(err)), "table_regression")
    # The internal routes refuse too, before vcovCL() could answer.
    expect_error(
      as_regression_frame(m, vcov = "CR1", cluster = d$lab),
      class = "spicy_unsupported_vcov"
    )
    expect_error(
      spicy:::compute_model_vcov(m, type = "CR1", cluster = d$lab),
      class = "spicy_unsupported_vcov"
    )
    # A cluster without a cluster-robust vcov: the hint does not send the
    # user to a refused token.
    w <- expect_warning(
      table_regression(m, cluster = ~lab),
      class = "spicy_ignored_arg"
    )
    expect_match(conditionMessage(w), hint, fixed = TRUE)
  }
  # The suggested refit, a binomial zero hurdle, keeps CR0 and CR1: vcovCL's
  # cluster sandwich, without and with G/(G-1).
  refit <- stats::update(negbin$hurdle_zero, zero.dist = "binomial")
  for (v in c("CR0", "CR1")) {
    vc <- spicy:::compute_model_vcov(refit, type = v, cluster = d$lab)
    own <- own_vcovCL(refit, d$lab, cadjust = v == "CR1")
    expect_equal(unname(vc), unname(own), tolerance = 1e-10)
    orc <- sandwich::vcovCL(
      refit,
      cluster = d$lab,
      type = "HC0",
      cadjust = v == "CR1"
    )
    expect_equal(
      unname(sqrt(diag(vc))),
      unname(sqrt(diag(orc))),
      tolerance = 1e-3
    )
  }

  # Poisson and geometric parts have no theta and keep CR0 and CR1.
  X <- stats::model.matrix(~ fem + ment, d)
  Z <- stats::model.matrix(~ment, d)
  for (dist in c("poisson", "geometric")) {
    m <- pscl::zeroinfl(art ~ fem + ment | ment, data = d, dist = dist)
    expect_identical(
      spicy:::.robust_vcov_support(m),
      c("classical", "CR0", "CR1"),
      info = dist
    )
    loglik_i <- function(p) {
      mu <- exp(drop(X %*% p[seq_len(ncol(X))]))
      pz <- stats::plogis(drop(Z %*% p[ncol(X) + seq_len(ncol(Z))]))
      f <- function(k, log = FALSE) {
        if (dist == "poisson") {
          stats::dpois(k, mu, log = log)
        } else {
          stats::dnbinom(k, size = 1, mu = mu, log = log)
        }
      }
      ifelse(
        d$art == 0,
        log(pz + (1 - pz) * f(0)),
        log(1 - pz) + f(d$art, log = TRUE)
      )
    }
    expect_cr0_hand(m, loglik_i, unname(stats::coef(m)), d$lab)
  }
  # The probability of a zero under each part of a hurdle, by its mean.
  p0 <- list(
    poisson = function(mu) exp(-mu),
    geometric = function(mu) 1 / (1 + mu),
    binomial = function(mu) 1 / (1 + mu)
  )
  for (dist in c("poisson", "geometric")) {
    for (zero in names(p0)) {
      m <- pscl::hurdle(
        art ~ fem + ment | ment,
        data = d,
        dist = dist,
        zero.dist = zero
      )
      expect_identical(
        spicy:::.robust_vcov_support(m),
        c("classical", "CR0", "CR1"),
        info = paste(dist, zero)
      )
      loglik_i <- function(p) {
        mu <- exp(drop(X %*% p[seq_len(ncol(X))]))
        none <- p0[[zero]](exp(drop(Z %*% p[ncol(X) + seq_len(ncol(Z))])))
        f <- if (dist == "poisson") {
          stats::dpois(d$art, mu, log = TRUE)
        } else {
          stats::dnbinom(d$art, size = 1, mu = mu, log = TRUE)
        }
        ifelse(
          d$art == 0,
          log(none),
          log1p(-none) + f - log1p(-p0[[dist]](mu))
        )
      }
      expect_cr0_hand(m, loglik_i, unname(stats::coef(m)), d$lab)
    }
  }
})

test_that("a hurdle negbin in both parts is told glmmTMB's zero hurdle is binomial", {
  skip_if_not_installed("pscl")
  skip_if_not_installed("glmmTMB")
  data("bioChemists", package = "pscl", envir = environment())
  d <- get("bioChemists", envir = environment())
  set.seed(2)
  d$lab <- factor(sample(1:40, nrow(d), TRUE))
  nb_nb <- pscl::hurdle(
    art ~ fem + ment | ment,
    data = d,
    dist = "negbin",
    zero.dist = "negbin"
  )
  nb_bin <- pscl::hurdle(art ~ fem + ment | ment, data = d, dist = "negbin")
  # Oracle, outside spicy: the glmmTMB fit the hint points to is the
  # binomial-zero hurdle, not the negbin-negbin one.
  tmb <- glmmTMB::glmmTMB(
    art ~ fem + ment,
    ziformula = ~ment,
    family = glmmTMB::truncated_nbinom2,
    data = d
  )
  expect_equal(
    as.numeric(stats::logLik(tmb)),
    as.numeric(stats::logLik(nb_bin)),
    tolerance = 1e-6
  )
  expect_gt(
    abs(as.numeric(stats::logLik(tmb)) - as.numeric(stats::logLik(nb_nb))),
    1
  )
  note <- "glmmTMB's zero hurdle is binomial"
  err <- expect_error(
    table_regression(nb_nb, vcov = "CR1", cluster = ~lab),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(err), note, fixed = TRUE)
  w <- expect_warning(
    table_regression(nb_nb, cluster = ~lab),
    class = "spicy_ignored_arg"
  )
  expect_match(conditionMessage(w), note, fixed = TRUE)
  # A binomial zero hurdle is the model glmmTMB fits: no such note.
  err <- expect_error(
    table_regression(nb_bin, vcov = "CR1", cluster = ~lab),
    class = "spicy_unsupported_vcov"
  )
  expect_false(grepl(note, conditionMessage(err), fixed = TRUE))
  w <- expect_warning(
    table_regression(nb_bin, cluster = ~lab),
    class = "spicy_ignored_arg"
  )
  expect_false(grepl(note, conditionMessage(w), fixed = TRUE))
})

## ---- CR0 wherever CR1 is served -------------------------------------------

test_that("a table under CR0 is that of CR1 without G / (G - 1)", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("mlogit")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("survival")
  skip_if_not_installed("marginaleffects")
  d <- cr0_data()
  long <- mlogit::dfidx(d, shape = "wide", choice = "m")
  Surv <- survival::Surv
  # A smaller and a larger model; the last six have a robust AME.
  pairs <- list(
    mlogit = list(
      mlogit::mlogit(m ~ 0 | x, data = long),
      mlogit::mlogit(m ~ 0 | x + f, data = long)
    ),
    survreg = list(
      survival::survreg(Surv(time, ev) ~ x, d),
      survival::survreg(Surv(time, ev) ~ x + f, d)
    ),
    gam = list(
      mgcv::gam(g ~ x + s(z), data = d),
      mgcv::gam(g ~ x + f + s(z), data = d)
    ),
    bam = list(
      mgcv::bam(cnt ~ x + s(z), stats::poisson(), d),
      mgcv::bam(cnt ~ x + f + s(z), stats::poisson(), d)
    ),
    betareg = list(
      betareg::betareg(p ~ x | z, data = d),
      betareg::betareg(p ~ x + f | z, data = d)
    ),
    zeroinfl = list(
      pscl::zeroinfl(cnt ~ x | z, d),
      pscl::zeroinfl(cnt ~ x + f | z, d)
    ),
    hurdle = list(
      pscl::hurdle(cnt ~ x | z, d),
      pscl::hurdle(cnt ~ x + f | z, d)
    )
  )
  shrink <- 24 / 25
  # mgcv gives a formula the global environment, where `d` is not.
  for (nm in c("gam", "bam")) {
    pairs[[nm]] <- lapply(pairs[[nm]], marginaleffects::set_modeldata, d)
  }
  for (nm in names(pairs)) {
    fit <- pairs[[nm]][[2L]]
    has_ame <- nm != "mlogit"
    tab <- function(v, ...) table_regression(..., vcov = v, cluster = d$id)
    long_of <- function(v) {
      tab(
        v,
        fit,
        show_columns = c("b", "se", if (has_ame) c("ame", "ame_se")),
        output = "long"
      )
    }
    a <- long_of("CR0")
    b <- long_of("CR1")
    expect_identical(a$term, b$term)
    expect_equal(a$estimate, b$estimate, tolerance = 1e-12)
    on <- !is.na(a$std.error)
    expect_gte(sum(on & a$estimate_type == "B"), 4L)
    if (has_ame) {
      expect_gte(sum(on & a$estimate_type == "ame"), 3L)
    }
    # Every standard error, and the tests on z.
    expect_lt(
      max(abs(a$std.error[on] / b$std.error[on] / sqrt(shrink) - 1)),
      1e-10
    )
    expect_true(all(a$df[on] == Inf))
    note <- attr(tab("CR0", fit), "note")
    expect_match(note, "cluster-robust (CR0)", fixed = TRUE)
    expect_no_match(note, "Satterthwaite", fixed = TRUE)
    # The change test: the Wald chi-square is G / (G - 1) times larger.
    change <- function(v) {
      out <- tab(v, pairs[[nm]], nested = TRUE, output = "data.frame")
      at <- out$variable == "wald_chi2_change"
      expect_identical(sum(at), 1L)
      as.numeric(out[at, grep("Model 2.*B$", names(out))])
    }
    expect_equal(change("CR0") * shrink, change("CR1"), tolerance = 1e-10)
  }
})

test_that("CR2, CR3 and CR1S are refused with the reason of the class", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("mlogit")
  skip_if_not_installed("survival")
  d <- cr0_data()
  long <- mlogit::dfidx(d, shape = "wide", choice = "m")
  fits <- list(
    survreg = survival::survreg(survival::Surv(time, ev) ~ x, d),
    tobit = AER::tobit(pmax(g, 0) ~ x, data = d),
    gam = mgcv::gam(g ~ x + s(z), data = d),
    betareg = betareg::betareg(p ~ x, data = d),
    mlogit = mlogit::mlogit(m ~ 0 | x, data = long),
    zeroinfl = pscl::zeroinfl(cnt ~ x | 1, d),
    hurdle = pscl::hurdle(cnt ~ x | 1, d)
  )
  several <- "not defined for a model with several linear predictors"
  leverage <- c(
    survreg = "not defined for a censored response",
    tobit = "not defined for a censored response",
    betareg = several,
    mlogit = several,
    zeroinfl = several,
    hurdle = several
  )
  for (nm in names(fits)) {
    for (v in c("CR2", "CR3", "CR1S")) {
      why <- if (nm == "gam") {
        "defined for a fit without a penalty"
      } else if (v == "CR1S") {
        "is the scaling of a linear regression"
      } else {
        leverage[[nm]]
      }
      # The public gate and the computation.
      calls <- list(
        function() table_regression(fits[[nm]], vcov = v, cluster = d$id),
        function() compute_model_vcov(fits[[nm]], v, d$id)
      )
      for (f in calls) {
        err <- expect_error(f(), class = "spicy_unsupported_vcov")
        expect_match(conditionMessage(err), why, fixed = TRUE)
        expect_match(
          conditionMessage(err),
          "This class supports: classical, CR0, CR1.",
          fixed = TRUE
        )
      }
    }
  }
})

## ---- vcovCL classes: a single cluster ---------------------------------------

test_that("vcovCL classes refuse a single cluster with a classed error", {
  skip_if_not_installed("survival")
  skip_if_not_installed("pscl")
  skip_if_not_installed("MASS")
  skip_if_not_installed("betareg")
  skip_if_not_installed("sandwich")
  data("bioChemists", package = "pscl", envir = environment())
  d <- get("bioChemists", envir = environment())
  n <- nrow(d)
  set.seed(5)
  d$y3 <- factor(cut(d$ment, c(-Inf, 3, 8, Inf)), ordered = TRUE)
  d$prop <- stats::plogis(stats::rnorm(n, -0.5 + 0.02 * d$ment, 0.5))
  fits <- list(
    zip = pscl::zeroinfl(art ~ fem + ment | ment, data = d),
    polr = MASS::polr(y3 ~ fem + art, data = d, Hess = TRUE),
    betareg = betareg::betareg(prop ~ ment, data = d)
  )
  # One distinct value, then one used level next to an unused one.
  clusters <- list(
    constant = rep(1L, n),
    one_used = factor(rep("a", n), levels = c("a", "b"))
  )
  for (nm in names(fits)) {
    for (cn in names(clusters)) {
      # Oracle: sandwich::vcovCL() itself cannot compute it from the
      # clusters the fit uses.
      expect_error(
        sandwich::vcovCL(
          fits[[nm]],
          cluster = droplevels(factor(clusters[[cn]])),
          type = "HC0",
          cadjust = TRUE
        )
      )
      expect_error(
        spicy:::compute_model_vcov(
          fits[[nm]],
          type = "CR1",
          cluster = clusters[[cn]]
        ),
        class = "spicy_invalid_input",
        regexp = "at least two clusters",
        info = paste(nm, cn)
      )
    }
  }
  # CR0 has no G - 1, and one cluster gives it a null matrix: refused too.
  # A survreg does not go by vcovCL().
  fits$survreg <- survival::survreg(survival::Surv(ment + 1) ~ fem, d)
  for (nm in names(fits)) {
    for (v in c("CR0", "CR1")) {
      expect_error(
        spicy:::compute_model_vcov(fits[[nm]], v, clusters$one_used),
        class = "spicy_invalid_input",
        regexp = "at least two clusters",
        info = paste(nm, v)
      )
    }
  }
  d$one <- 1L
  expect_error(
    table_regression(fits$zip, vcov = "CR1", cluster = ~one),
    class = "spicy_invalid_input",
    regexp = "at least two clusters"
  )
})

## ---- vcovCL classes: unused factor levels -----------------------------------

test_that("vcovCL classes count only the clusters the fit uses", {
  skip_if_not_installed("pscl")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("glmmTMB", "1.1.15")
  data("bioChemists", package = "pscl", envir = environment())
  d <- get("bioChemists", envir = environment())
  set.seed(1)
  d$lab <- factor(sample(1:60, nrow(d), TRUE))
  # The analysis keeps 30 labs; the factor keeps its 60 levels.
  d2 <- subset(d, as.integer(lab) <= 30)
  expect_identical(nlevels(d2$lab), 60L)
  expect_identical(length(unique(d2$lab)), 30L)
  zp <- pscl::zeroinfl(art ~ fem + ment | ment, data = d2)
  # vcovCL() takes G from the factor levels: the oracle has them dropped.
  own <- own_vcovCL(zp, droplevels(d2$lab))
  expect_equal(
    unname(spicy:::compute_model_vcov(zp, type = "CR1", cluster = d2$lab)),
    unname(own),
    tolerance = 1e-10
  )
  lo <- table_regression(zp, vcov = "CR1", cluster = ~lab, output = "long")
  lo <- lo[lo$estimate_type == "B" & !is.na(lo$std.error), ]
  expect_equal(lo$std.error, unname(sqrt(diag(own))), tolerance = 1e-10)
  oracle <- sandwich::vcovCL(
    zp,
    cluster = droplevels(d2$lab),
    type = "HC0",
    cadjust = TRUE
  )
  expect_equal(lo$std.error, unname(sqrt(diag(oracle))), tolerance = 1e-3)
  # The glmmTMB twin, whose CR1 counts the clusters it sees, agrees.
  tz <- glmmTMB::glmmTMB(
    art ~ fem + ment,
    ziformula = ~ment,
    family = stats::poisson,
    data = d2,
    start = list(
      beta = unname(stats::coef(zp, "count")),
      betazi = unname(stats::coef(zp, "zero"))
    )
  )
  lt <- table_regression(tz, vcov = "CR1", cluster = ~lab, output = "long")
  lt <- lt[lt$estimate_type == "B" & !is.na(lt$std.error), ]
  expect_equal(lt$std.error, lo$std.error, tolerance = 1e-3)
})

## ---- Phase 3 matrix (lot T2) ----------------------------------------------

# Phase 3 matrix: rd-vcov-classes:cr-only-class-set
# The classes not yet covered by a per-class refusal test: lme, polr,
# clm, betareg, survreg. Each supports classical + CR* ONLY: HC* and the
# lm/glm-refitting resamplers are refused up front. lme computes CR2
# (clubSandwich); the vcovCL() classes compute CR0 and CR1 and refuse CR2.
# glmmTMB takes only CR0 and CR1, from its own sandwich (no valid
# clubSandwich backend), and svyglm is classical-only (design-native
# variance): HC*, CR2 and the resamplers are refused for both.
test_that("cr-only classes refuse HC* / bootstrap and accept their CR token", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("betareg")
  skip_if_not_installed("survival")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  set.seed(7)
  n <- 200
  d <- data.frame(
    x1 = rnorm(n),
    g = factor(sample(10, n, TRUE))
  )
  d$y <- 1 + 0.5 * d$x1 + rnorm(n)
  d$yo <- factor(sample(1:3, n, TRUE), ordered = TRUE)
  d$yp <- pmin(pmax(plogis(0.3 * d$x1 + rnorm(n)), 1e-3), 1 - 1e-3)
  d$time <- rexp(n, exp(-0.2 * d$x1))
  d$status <- rbinom(n, 1, 0.7)
  fits <- list(
    lme = nlme::lme(y ~ x1, random = ~ 1 | g, data = d),
    polr = MASS::polr(yo ~ x1, data = d, Hess = TRUE),
    clm = ordinal::clm(yo ~ x1, data = d),
    betareg = betareg::betareg(yp ~ x1, data = d),
    survreg = survival::survreg(survival::Surv(time, status) ~ x1, data = d)
  )
  for (nm in names(fits)) {
    for (v in c("HC3", "bootstrap")) {
      expect_error(
        suppressWarnings(table_regression(
          fits[[nm]],
          vcov = v,
          output = "data.frame"
        )),
        class = "spicy_unsupported_vcov",
        info = paste(nm, v)
      )
    }
    cr <- if (identical(nm, "lme")) "CR2" else "CR1"
    out <- suppressWarnings(table_regression(
      fits[[nm]],
      vcov = cr,
      cluster = d$g,
      output = "data.frame"
    ))
    expect_s3_class(out, "data.frame")
    expect_gt(nrow(out), 0L)
    if (!identical(nm, "lme")) {
      expect_error(
        table_regression(fits[[nm]], vcov = "CR2", cluster = d$g),
        class = "spicy_unsupported_vcov",
        info = nm
      )
    }
  }
})

test_that("glmmTMB and svyglm refuse HC*, CR2 and the resamplers", {
  # suppressWarnings: absorbs the advisory TMB-version warning some
  # local toolchains emit on the first glmmTMB namespace load.
  suppressWarnings(requireNamespace("glmmTMB", quietly = TRUE))
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("survey")
  set.seed(7)
  n <- 200
  d <- data.frame(x1 = rnorm(n), g = factor(sample(10, n, TRUE)))
  d$y <- 1 + 0.5 * d$x1 + rnorm(n)
  des <- suppressWarnings(survey::svydesign(id = ~1, data = d))
  fits <- list(
    glmmTMB = suppressWarnings(glmmTMB::glmmTMB(y ~ x1 + (1 | g), data = d)),
    svyglm = survey::svyglm(y ~ x1, design = des)
  )
  for (nm in names(fits)) {
    for (v in c("HC3", "CR2", "bootstrap")) {
      expect_error(
        suppressWarnings(table_regression(
          fits[[nm]],
          vcov = v,
          cluster = if (grepl("^CR", v)) d$g else NULL,
          output = "data.frame"
        )),
        class = "spicy_unsupported_vcov",
        info = paste(nm, v)
      )
    }
  }
})

test_that("structure-aware refusal messages: multinom HC3", {
  skip_if_not_installed("nnet")
  # multinom HC3: the reason is named.
  f_mn <- nnet::multinom(
    employment_status ~ age,
    data = sochealth,
    trace = FALSE
  )
  err2 <- expect_error(
    table_regression(f_mn, vcov = "HC3"),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(err2), "by its leverage", fixed = TRUE)
})

test_that("CR1S reproduces Stata regress vce(cluster): vcovCL(HC1) SE + t(G-1)", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  set.seed(21)
  n <- 180
  d <- data.frame(
    x1 = rnorm(n),
    x2 = rnorm(n),
    g = factor(sample(12, n, TRUE))
  )
  d$y <- 1 + 0.4 * d$x1 - 0.2 * d$x2 + rnorm(n)
  fit <- lm(y ~ x1 + x2, data = d)
  fr <- as_regression_frame(
    fit,
    vcov = "CR1S",
    cluster = d$g,
    cluster_name = "g"
  )
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  # SE oracle: sandwich's Stata-equivalent cluster sandwich.
  orc <- sqrt(diag(sandwich::vcovCL(fit, cluster = d$g, type = "HC1")))
  expect_equal(unname(b$std_error), unname(orc[b$term]), tolerance = 1e-10)
  # Inference: t on G - 1 df (12 clusters -> 11), Stata's reference.
  expect_true(all(b$df == 11))
  expect_true(all(b$test_type == "t"))
  expect_equal(
    b$p_value,
    2 * stats::pt(abs(b$estimate / b$std_error), df = 11, lower.tail = FALSE),
    tolerance = 1e-12
  )
  crit <- stats::qt(0.975, df = 11)
  expect_equal(b$ci_upper - b$estimate, crit * b$std_error, tolerance = 1e-10)
  # Footer names the convention (the lm path formats the label at
  # footer time from vcov_kind, not in the frame).
  note <- paste(
    attr(table_regression(fit, vcov = "CR1S", cluster = ~g), "note"),
    collapse = "\n"
  )
  expect_match(
    note,
    "cluster-robust (CR1S, t(G\u22121)), clusters by g",
    fixed = TRUE
  )
  # glm is refused with the Stata-ML explanation.
  gfit <- glm(I(y > 1) ~ x1, data = d, family = binomial)
  err <- expect_error(
    table_regression(gfit, vcov = "CR1S", cluster = d$g),
    class = "spicy_unsupported_vcov"
  )
  expect_match(conditionMessage(err), "ML commands", fixed = TRUE)
  # Without cluster: the CR-requires-cluster gate fires.
  expect_error(
    table_regression(fit, vcov = "CR1S"),
    class = "spicy_invalid_input"
  )
})

test_that("a formula cluster follows the fit's subset and its NA rows", {
  skip_if_not_installed("sandwich")
  skip_if_not_installed("MASS")
  skip_if_not_installed("betareg")
  set.seed(2)
  n <- 240
  d <- data.frame(
    x = stats::rnorm(n),
    grp = factor(sample(letters[1:4], n, TRUE)),
    cl = sample(1:15, n, TRUE)
  )
  d$y <- stats::rbinom(n, 1, stats::plogis(0.4 * d$x))
  d$o <- factor(sample(1:3, n, TRUE))
  d$p <- stats::plogis(d$x / 2 + stats::rnorm(n) / 2)
  d$x[c(3, 50, 77)] <- NA
  rownames(d) <- paste0("r", seq_len(n))
  # The cluster of the rows the fits use, built by hand.
  cl_used <- d$cl[d$grp != "c" & !is.na(d$x)]
  se <- function(fit) {
    out <- table_regression(fit, cluster = ~cl, vcov = "CR1", output = "long")
    b <- out[out$estimate_type == "B" & !is.na(out$std.error), ]
    stats::setNames(b$std.error, b$term)
  }
  oracle <- function(fit) {
    sqrt(diag(sandwich::vcovCL(fit, cluster = cl_used, type = "HC0")))
  }
  g <- stats::glm(y ~ x, binomial, data = d, subset = grp != "c")
  fits <- list(
    glm = g,
    lm = stats::lm(p ~ x, data = d, subset = grp != "c"),
    polr = MASS::polr(o ~ x, data = d, subset = grp != "c", Hess = TRUE),
    betareg = betareg::betareg(p ~ x, data = d, subset = grp != "c")
  )
  for (nm in names(fits)) {
    s <- se(fits[[nm]])
    expect_equal(s, oracle(fits[[nm]])[names(s)], tolerance = 1e-6, info = nm)
  }
  # glmmTMB without random effects: CR1 is vcovCL() of its glm twin.
  skip_if_not_installed("glmmTMB", "1.1.15")
  tm <- glmmTMB::glmmTMB(
    y ~ x,
    family = binomial,
    data = d,
    subset = grp != "c"
  )
  s <- se(tm)
  expect_equal(s, oracle(g)[names(s)], tolerance = 1e-6)
})

test_that("the cluster-robust variance of an ill-conditioned polr holds", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  set.seed(4)
  n <- 400L
  d <- data.frame(x = rnorm(n), id = rep(1:40, 10))
  d$year <- 1999 + (7 * seq_len(n)) %% 17
  d$since <- d$year - 2007
  d$ord <- cut(
    0.4 * d$x + rnorm(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  ame_se <- function(fit) {
    rows <- withCallingHandlers(
      as.data.frame(table_regression(
        fit,
        vcov = "CR1",
        cluster = d$id,
        show_columns = c("b", "ame", "ame_se"),
        output = "long"
      )),
      spicy_nonconvergence = function(w) invokeRestart("muffleWarning")
    )
    rows$std.error[rows$estimate_type == "ame"]
  }
  centered <- ame_se(
    MASS::polr(ord ~ x + since + I(since^2), d, Hess = TRUE)
  )
  expect_length(centered, 6L)
  # Not centered, the information has a condition number of 1e11. The search
  # stops elsewhere from each start.
  raw <- MASS::polr(ord ~ x + year + I(year^2), d, Hess = TRUE)
  from <- c(stats::coef(raw), raw$zeta)
  se <- vapply(
    c(0, 1e-12, 1e-10, 1e-8, 1e-6),
    function(move) {
      fit <- MASS::polr(
        ord ~ x + year + I(year^2),
        d,
        start = from * (1 + move * c(1, -1, 1, -1, 1)),
        Hess = TRUE
      )
      V <- .dmd_cluster_vcov(fit, .score_rows(fit), d$id, rep(TRUE, n), "CR1")
      axes <- eigen(stats::cov2cor(V), symmetric = TRUE, only.values = TRUE)
      expect_gt(min(axes$values), -1e-13)
      ame_se(fit)
    },
    numeric(6)
  )
  expect_false(anyNA(se))
  expect_lt(max(abs(se / se[, 1L] - 1)), 0.03)
  # The AME of x do not depend on the origin of the year. The searches stop
  # short of the maximum, which the centered fit reaches.
  expect_lt(max(abs(se[1:3, ] / centered[1:3] - 1)), 0.13)
})
