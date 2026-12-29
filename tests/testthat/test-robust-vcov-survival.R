# C2 increment 3: cluster-robust SEs for survival fits.
#   * coxph -> Lin & Wei grouped-dfbeta (= coxph(cluster=)); field standard.
#   * survreg -> the cluster sandwich of its scores, survival's robust variance.

test_that("coxph CR* matches the native Lin-Wei robust SE exactly", {
  skip_if_not_installed("survival")
  lung2 <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  f <- survival::coxph(survival::Surv(time, status) ~ age + sex, lung2)
  fr <- as_regression_frame(
    f,
    vcov = "CR0",
    cluster = lung2$inst,
    cluster_name = "inst"
  )
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  # Native Lin-Wei = coxph(... + cluster()).
  native <- sqrt(diag(
    survival::coxph(
      survival::Surv(time, status) ~ age + sex + survival::cluster(inst),
      lung2
    )$var
  ))
  expect_equal(unname(b$std_error), unname(native), tolerance = 1e-6)
  expect_true(all(b$test_type == "z"))
  expect_identical(
    fr$info$vcov_label,
    "cluster-robust (Lin-Wei), clusters by inst"
  )
  # The Lin-Wei sandwich has no small-sample factor: CR0 is its one token,
  # and the others are refused rather than mapped onto it.
  for (v in c("CR1", "CR2", "CR3")) {
    expect_error(
      as_regression_frame(f, vcov = v, cluster = lung2$inst),
      class = "spicy_unsupported_vcov"
    )
    expect_error(
      table_regression(f, vcov = v, cluster = ~inst),
      "This class supports: classical, CR0.",
      fixed = TRUE,
      class = "spicy_unsupported_vcov"
    )
  }
})

test_that("coxph CR* differs from (and is not) the model-based SE", {
  skip_if_not_installed("survival")
  lung2 <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  f <- survival::coxph(survival::Surv(time, status) ~ age + sex, lung2)
  se_model <- as_regression_frame(f, vcov = "model")$coefs
  se_model <- se_model$std_error[se_model$estimate_type == "B"]
  se_rob <- as_regression_frame(f, vcov = "CR0", cluster = lung2$inst)$coefs
  se_rob <- se_rob$std_error[se_rob$estimate_type == "B"]
  expect_false(isTRUE(all.equal(se_model, se_rob)))
})

test_that("survreg CR* matches sandwich::vcovCL", {
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  lung2 <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  sf <- survival::survreg(
    survival::Surv(time, status) ~ age + sex,
    lung2,
    dist = "weibull"
  )
  fr <- as_regression_frame(
    sf,
    vcov = "CR1",
    cluster = lung2$inst,
    cluster_name = "inst"
  )
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  oracle <- sqrt(diag(sandwich::vcovCL(sf, cluster = lung2$inst)))[seq_len(nrow(
    b
  ))]
  expect_equal(unname(b$std_error), unname(oracle), tolerance = 1e-6)
  expect_identical(fr$info$vcov_label, "cluster-robust (CR1), clusters by inst")
})

# survival's own robust variance, times G / (G - 1), and a sandwich whose
# scores and information are the derivatives of the log-likelihood by
# subject written here.
test_that("CR1 of a survreg counts its strata, its weights and its own robust variance", {
  skip_on_cran()
  skip_if_not_installed("numDeriv")
  d <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  d$sexf <- factor(d$sex)
  d$h <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  d$w <- rep(1:3, length.out = nrow(d))
  d$o <- seq(-0.3, 0.3, length.out = nrow(d))
  G <- length(unique(d$inst))
  Surv <- survival::Surv
  dead <- d$status == 2
  # `at`: the column of the scale of each row, NULL for a fixed scale.
  loglik <- function(X, at, w = 1, o = 0, fixed = NULL) {
    p <- ncol(X)
    function(t) {
      sigma <- if (is.null(at)) fixed else exp(t[p + at])
      b <- exp(drop(X %*% t[seq_len(p)]) + o)
      w *
        ifelse(
          dead,
          stats::dweibull(d$time, 1 / sigma, b, log = TRUE),
          stats::pweibull(d$time, 1 / sigma, b, FALSE, log.p = TRUE)
        )
    }
  }
  one <- rep(1L, nrow(d))
  X2 <- stats::model.matrix(~ age + sexf, d)
  X1 <- X2[, 1:2]
  strata <- survival::strata
  cases <- list(
    plain = list(quote(Surv(time, status) ~ age + sexf), loglik(X2, one)),
    weights = list(
      quote(Surv(time, status) ~ age + sexf + offset(o)),
      loglik(X2, one, d$w, d$o),
      weights = quote(w)
    ),
    strata_and_effect = list(
      quote(Surv(time, status) ~ age + sexf + strata(sexf)),
      loglik(X2, as.integer(d$sexf))
    ),
    strata_alone = list(
      quote(Surv(time, status) ~ age + strata(sexf)),
      loglik(X1, as.integer(d$sexf))
    ),
    three_strata_weights = list(
      quote(Surv(time, status) ~ age + strata(h) + sexf),
      loglik(X2, as.integer(d$h), d$w),
      weights = quote(w)
    ),
    fixed_scale = list(
      quote(Surv(time, status) ~ age),
      loglik(X1, NULL, fixed = 1),
      scale = 1
    )
  )
  for (nm in names(cases)) {
    case <- cases[[nm]]
    args <- c(list(case[[1L]], data = quote(d)), case[-(1:2)])
    fit <- eval(as.call(c(quote(survival::survreg), args)))
    own <- eval(as.call(c(
      quote(survival::survreg),
      args,
      list(cluster = quote(inst), robust = TRUE)
    )))
    theta <- unname(stats::coef(fit))
    if (nm != "fixed_scale") {
      theta <- c(theta, unname(log(fit$scale)))
    }
    ll <- case[[2L]]
    expect_equal(sum(ll(theta)), as.numeric(logLik(fit)), tolerance = 1e-10)
    J <- rowsum(numDeriv::jacobian(ll, theta), d$inst)
    D <- solve(-numDeriv::hessian(function(t) sum(ll(t)), theta))
    hand <- D %*% crossprod(J) %*% D * G / (G - 1)
    V <- compute_model_vcov(fit, "CR1", d$inst)
    expect_equal(unname(V), own$var * G / (G - 1), tolerance = 1e-8, label = nm)
    # A numerical derivative: 1e-9 apart on Windows.
    expect_lt(max(abs(sqrt(diag(V) / diag(hand)) - 1)), 1e-3, label = nm)
    # A fit with a robust variance of its own gives the same matrix.
    expect_equal(
      compute_model_vcov(own, "CR1", d$inst),
      V,
      tolerance = 1e-10,
      label = nm
    )
    # The rows of the table.
    b <- table_regression(fit, vcov = "CR1", cluster = d$inst, output = "long")
    b <- b[b$estimate_type == "B" & !is.na(b$std.error), ]
    p <- length(stats::coef(fit))
    expect_equal(b$std.error, sqrt(diag(V))[seq_len(p)], tolerance = 1e-10)
  }
})

# Doubling every weight doubles the scores and halves the model variance.
test_that("CR1 of a survreg does not depend on the scale of its weights", {
  skip_on_cran()
  d <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  two <- rep(2, nrow(d))
  one <- rep(1:3, length.out = nrow(d))
  double <- 2 * one
  se <- function(fit) {
    sqrt(diag(compute_model_vcov(fit, "CR1", d$inst)))
  }
  f <- survival::Surv(time, status) ~ age + sex
  plain <- survival::survreg(f, d)
  expect_equal(
    se(survival::survreg(f, d, weights = two)),
    se(plain),
    tolerance = 1e-6
  )
  weighted <- survival::survreg(f, d, weights = one)
  expect_equal(
    se(survival::survreg(f, d, weights = double)),
    se(weighted),
    tolerance = 1e-6
  )
  expect_gt(max(abs(se(weighted) / se(plain) - 1)), 0.05)
})

test_that("CR1 of a survreg fitted with na.exclude is that of na.omit", {
  skip_on_cran()
  fit <- function(na) {
    survival::survreg(
      survival::Surv(time, status) ~ age + ph.karno,
      survival::lung,
      na.action = na
    )
  }
  omitted <- fit(stats::na.omit)
  excluded <- fit(stats::na.exclude)
  expect_gt(length(omitted$na.action), 0L)
  id <- rep_len(1:20, stats::nobs(omitted))
  expect_equal(
    compute_model_vcov(excluded, "CR1", id),
    compute_model_vcov(omitted, "CR1", id),
    tolerance = 1e-12
  )
})

test_that("survival HC* / bootstrap are refused", {
  skip_if_not_installed("survival")
  f <- survival::coxph(survival::Surv(time, status) ~ age, survival::lung)
  expect_error(
    table_regression(f, vcov = "HC3", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
  expect_error(
    table_regression(f, vcov = "bootstrap", output = "data.frame"),
    class = "spicy_unsupported_vcov"
  )
})

# C2 audit finding #2 (critical): for a CENSORED Cox fit stats::nobs() is the
# EVENT count, but the Lin-Wei sandwich needs a SUBJECT-length cluster (one per
# dfbeta row = fit$n). The public table_regression() path must accept the
# subject-length cluster (the validator now uses .expected_cluster_length()).
# Earlier tests only drove the internal as_regression_frame() path, bypassing
# the validator -- which is exactly why the defect was missed.
test_that("censored coxph: public table_regression accepts a subject-length cluster", {
  skip_if_not_installed("survival")
  lung2 <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "inst"
  )])
  f <- survival::coxph(survival::Surv(time, status) ~ age + sex, lung2)
  # Sanity: censoring makes nobs() (events) < subjects (dfbeta rows).
  expect_lt(stats::nobs(f), nrow(stats::residuals(f, type = "dfbeta")))
  expect_identical(
    spicy:::.expected_cluster_length(f),
    as.integer(nrow(stats::residuals(f, type = "dfbeta")))
  )

  out <- table_regression(
    f,
    vcov = "CR0",
    cluster = lung2$inst,
    output = "data.frame"
  )
  expect_s3_class(out, "data.frame")
  expect_gt(nrow(out), 0L)

  # SE equal the native Lin-Wei robust fit. coxph()$var carries no dimnames, so
  # name it from coef() before matching by term.
  fr <- as_regression_frame(f, vcov = "CR0", cluster = lung2$inst)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !(fr$coefs$is_ref %in% TRUE), ]
  rf <- survival::coxph(
    survival::Surv(time, status) ~ age + sex + survival::cluster(inst),
    lung2
  )
  native <- stats::setNames(sqrt(diag(rf$var)), names(stats::coef(rf)))
  expect_equal(b$std_error, unname(native[b$term]), tolerance = 1e-6)

  # The (wrong) event-length cluster is now rejected cleanly, not crashed.
  expect_error(
    table_regression(
      f,
      vcov = "CR0",
      cluster = rep(1L, stats::nobs(f)),
      output = "data.frame"
    ),
    class = "spicy_invalid_input"
  )
})

test_that("coxph: a formula cluster aligns with the rows the fit kept", {
  skip_if_not_installed("survival")
  lung3 <- survival::lung
  lung3$g <- rep(1:20, length.out = nrow(lung3))
  # ph.ecog has one missing value: the fit keeps 227 of the 228 rows.
  f <- survival::coxph(
    survival::Surv(time, status) ~ age + sex + ph.ecog,
    lung3
  )
  expect_identical(f$n, nrow(lung3) - 1L)
  out <- table_regression(
    f,
    vcov = "CR0",
    cluster = ~g,
    output = "data.frame"
  )
  rf <- survival::coxph(
    survival::Surv(time, status) ~ age + sex + ph.ecog,
    lung3,
    cluster = g
  )
  expect_equal(
    out$SE[out$.row_role == "coef"],
    sqrt(diag(rf$var)),
    tolerance = 1e-6
  )
})
