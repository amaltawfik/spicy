# Parametric (AFT) estimands: survreg curves are closed-form, so the
# standardized survival is smooth and the RMST integral is numeric on
# a smooth function. Oracles: flexsurv::standsurv (type = "rmst",
# contrast = "difference") on the same Weibull fit, pinned -64.46022;
# and the closed-form exponential RMST at machine precision.

.aft_lung <- function() {
  d <- stats::na.omit(
    survival::lung[, c("time", "status", "age", "sex", "ph.ecog")]
  )
  d$sex <- factor(d$sex, 1:2, c("male", "female"))
  d$ecog <- factor(ifelse(d$ph.ecog >= 1, "ecog1plus", "ecog0"))
  d
}


test_that("Weibull AFT point estimate matches the pinned flexsurv oracle", {
  skip_if_not_installed("survival")
  d <- .aft_lung()
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age + ecog + sex,
    data = d,
    dist = "weibull"
  )
  pts <- spicy:::.survreg_estimand_points(
    fit,
    spicy:::.survreg_estimand_data(fit),
    want_rmst = TRUE,
    want_risk = TRUE,
    tau = 500,
    at_time = 500
  )
  # Pinned 2026-07-10 against flexsurv 2.x standsurv(type = "rmst",
  # contrast = "difference") on the same fit.
  expect_equal(
    pts$rmst[pts$term == "ecogecog1plus"],
    -64.46022,
    tolerance = 1e-5
  )

  skip_if_not_installed("flexsurv")
  ff <- flexsurv::flexsurvreg(
    survival::Surv(time, status) ~ age + ecog + sex,
    data = d,
    dist = "weibull"
  )
  ss <- flexsurv::standsurv(
    ff,
    type = "rmst",
    at = list(list(ecog = "ecog0"), list(ecog = "ecog1plus")),
    t = 500,
    contrast = "difference"
  )
  expect_equal(
    pts$rmst[pts$term == "ecogecog1plus"],
    as.data.frame(ss)$contrast2_1,
    tolerance = 1e-4
  )
})


test_that("exponential AFT reproduces the closed-form RMST difference", {
  skip_if_not_installed("survival")
  set.seed(9)
  n <- 1500
  x <- factor(sample(c("a", "b"), n, TRUE))
  tt <- stats::rexp(n, ifelse(x == "b", 0.02, 0.01))
  cens <- stats::runif(n, 0, 200)
  dd <- data.frame(t = pmin(tt, cens), ev = as.integer(tt <= cens), x = x)
  fe <- survival::survreg(
    survival::Surv(t, ev) ~ x,
    data = dd,
    dist = "exponential"
  )
  lam <- function(lev) {
    exp(-stats::predict(fe, newdata = data.frame(x = lev), type = "lp"))
  }
  tau <- 100
  analytic <- (1 - exp(-lam("b") * tau)) /
    lam("b") -
    (1 - exp(-lam("a") * tau)) / lam("a")
  pts <- spicy:::.survreg_estimand_points(
    fe,
    spicy:::.survreg_estimand_data(fe),
    want_rmst = TRUE,
    want_risk = FALSE,
    tau = tau,
    at_time = NULL
  )
  expect_equal(pts$rmst[pts$term == "xb"], unname(analytic), tolerance = 1e-7)
})


test_that("the survreg table renders TR next to the estimand columns", {
  skip_if_not_installed("survival")
  d <- .aft_lung()
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    dist = "weibull"
  )
  set.seed(31)
  out <- paste(
    capture.output(print(table_regression(
      fit,
      show_columns = c("b", "rmst"),
      tau = 500,
      boot_n = 30,
      exponentiate = TRUE
    ))),
    collapse = "\n"
  )
  expect_match(out, "dRMST (500)", fixed = TRUE)
  expect_match(out, "g-computation", fixed = TRUE)
  expect_match(out, "TR", fixed = TRUE)
})


test_that("the robust variance of a survreg fit leaves its estimands as they are", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .aft_lung()
  rows <- lapply(c(FALSE, TRUE), function(robust) {
    fit <- eval(bquote(survival::survreg(
      survival::Surv(time, status) ~ age + ecog,
      d,
      robust = .(robust)
    )))
    set.seed(31)
    cf <- expect_no_warning(as_regression_frame(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 500,
      at_time = 500,
      boot_n = 2
    ))$coefs
    cf[
      cf$estimate_type %in% c("rmst", "risk_diff"),
      c("estimate_type", "term", "estimate", "std_error")
    ]
  })
  expect_gt(nrow(rows[[1L]]), 0L)
  expect_equal(rows[[2L]], rows[[1L]])
})


test_that("stratified survreg fits are refused", {
  skip_if_not_installed("survival")
  d <- .aft_lung()
  fs <- survival::survreg(
    survival::Surv(time, status) ~ age + strata(sex) + sex,
    data = d
  )
  expect_error(
    table_regression(fs, show_columns = c("b", "rmst"), tau = 500, boot_n = 10),
    class = "spicy_invalid_input"
  )
})


test_that("a tobit fit gets no RMST or risk-difference columns", {
  skip_if_not_installed("AER")
  skip_if_not_installed("survival")
  d <- data.frame(x = seq(-2, 2, length.out = 60))
  d$y <- pmax(0, 0.5 + d$x + rep(c(-0.6, 0.3, 0.8), 20))
  fit <- AER::tobit(y ~ x, data = d)
  err <- expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 1, boot_n = 10),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "tobit models a censored response, not a time to event",
    fixed = TRUE
  )
  for (cols in list("risk_diff_ci", c("b", "rmst_p", "risk_diff"))) {
    expect_error(
      table_regression(
        fit,
        show_columns = cols,
        tau = 1,
        at_time = 1,
        boot_n = 10
      ),
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    table_regression(fit, tau = 1),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, at_time = 1),
    class = "spicy_invalid_input"
  )
})


test_that("survreg data recovery fails loudly when the data is gone or stale", {
  skip_if_not_installed("survival")
  d <- .aft_lung()
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    dist = "weibull"
  )
  fit_gone <- fit
  fit_gone$call$data <- quote(.spicy_no_such_object.)
  expect_error(
    spicy:::.survreg_estimand_data(fit_gone),
    class = "spicy_invalid_input"
  )
  d_half <- d[seq_len(100), ]
  fit_stale <- fit
  fit_stale$call$data <- quote(d_half)
  environment(fit_stale$terms) <- environment()
  expect_error(
    spicy:::.survreg_estimand_data(fit_stale),
    class = "spicy_invalid_input"
  )
})


test_that("a survreg fit with `subset` gets the columns of the filtered data", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .aft_lung()
  min_age <- 55
  f <- survival::Surv(time, status) ~ age + ecog
  sub <- survival::survreg(f, data = d, subset = age > min_age)
  pre <- survival::survreg(f, data = d[d$age > min_age, ])
  cols <- function(fit) {
    set.seed(31)
    out <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 500,
      at_time = 365,
      boot_n = 10,
      output = "long"
    ))
    out[out$estimate_type %in% c("rmst", "risk_diff"), ]
  }
  a <- cols(sub)
  b <- cols(pre)
  expect_gt(nrow(a), 0L)
  expect_equal(a$estimate, b$estimate, tolerance = 1e-10)
  expect_equal(a$std.error, b$std.error, tolerance = 1e-10)
  # A numeric subset selects rows by position, as in model.frame().
  idx <- which(d$age > min_age)
  by_idx <- survival::survreg(f, data = d, subset = idx)
  expect_identical(
    nrow(spicy:::.survreg_estimand_data(by_idx)),
    length(idx)
  )
})
