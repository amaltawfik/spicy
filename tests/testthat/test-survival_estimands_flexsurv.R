# RMST-difference and risk-difference columns of flexsurvreg() and
# flexsurvspline() fits: the curves of the fitted distribution, one per
# subject, standardized as those of a survreg fit.

fs_lung <- function() {
  d <- survival::lung
  d$sex <- factor(d$sex, labels = c("m", "f"))
  d$w <- rep(c(0.5, 2, 1.5), length.out = nrow(d))
  d
}

fs_points <- function(fit, tau = 365, at = 365) {
  fit <- .flexsurv_estimand_view(fit)
  .flexsurv_estimand_points(
    fit,
    .flexsurv_estimand_data(fit),
    TRUE,
    TRUE,
    tau,
    at
  )
}


test_that("the estimates are those of flexsurv::standsurv()", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  d <- fs_lung()
  f <- Surv(time, status) ~ age + sex
  dists <- c(
    "exp",
    "weibull",
    "lnorm",
    "llogis",
    "gompertz",
    "gengamma",
    "gamma"
  )
  fits <- lapply(
    stats::setNames(dists, dists),
    function(k) flexsurv::flexsurvreg(f, data = d, dist = k)
  )
  fits$spline <- flexsurv::flexsurvspline(f, data = d, k = 1)
  fits$ancillary <- flexsurv::flexsurvreg(
    f,
    anc = list(shape = ~sex),
    data = d,
    dist = "weibull"
  )
  fits$interaction <- flexsurv::flexsurvreg(
    Surv(time, status) ~ age * sex,
    data = d,
    dist = "weibull"
  )
  for (nm in names(fits)) {
    pts <- fs_points(fits[[nm]])
    expect_identical(pts$term, c("age", "sexf"), info = nm)
    std <- function(type) {
      s <- suppressMessages(flexsurv::standsurv(
        fits[[nm]],
        newdata = d,
        at = list(list(sex = "m"), list(sex = "f")),
        t = 365,
        type = type,
        contrast = "difference"
      ))
      as.data.frame(s)$contrast2_1
    }
    expect_lt(abs(pts$rmst[2L] - std("rmst")), 1e-4)
    expect_lt(abs(pts$risk[2L] + std("survival")), 1e-4)
  }
})


test_that("a flexsurvreg has the columns of the survreg it repeats", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  d <- fs_lung()
  f <- Surv(time, status) ~ age + sex
  pairs <- list(
    weibull = list(
      flexsurv::flexsurvreg(f, data = d, dist = "weibull"),
      survival::survreg(f, data = d)
    ),
    lognormal = list(
      flexsurv::flexsurvreg(f, data = d, dist = "lnorm"),
      survival::survreg(f, data = d, dist = "lognormal")
    ),
    weights = list(
      flexsurv::flexsurvreg(f, data = d, weights = w, dist = "weibull"),
      survival::survreg(f, data = d, weights = w)
    ),
    rows = list(
      flexsurv::flexsurvreg(
        Surv(time, status) ~ age + sex + ph.ecog,
        data = d,
        subset = age > 50,
        dist = "weibull"
      ),
      survival::survreg(
        Surv(time, status) ~ age + sex + ph.ecog,
        data = d,
        subset = age > 50
      )
    )
  )
  for (nm in names(pairs)) {
    a <- fs_points(pairs[[nm]][[1L]])
    s <- pairs[[nm]][[2L]]
    b <- .survreg_estimand_points(
      s,
      .survreg_estimand_data(s),
      TRUE,
      TRUE,
      365,
      365
    )
    expect_gt(nrow(a), 1L)
    expect_identical(a$term, b$term, info = nm)
    # Two optimizers: 1e-5 of the RMST difference, in relative terms.
    expect_equal(a$rmst, b$rmst, tolerance = 1e-5, info = nm)
    expect_equal(a$risk, b$risk, tolerance = 1e-5, info = nm)
  }

  # The table: same seed, same rows drawn, the same standard errors.
  tab <- function(m) {
    set.seed(5)
    table_regression(
      m,
      show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_se"),
      tau = "minmax",
      at_time = 365,
      boot_n = 8
    )
  }
  a <- tab(pairs$weights[[1L]])
  b <- tab(pairs$weights[[2L]])
  ta <- broom::tidy(a)
  tb <- broom::tidy(b)
  ta <- ta[ta$estimate_type %in% c("rmst", "risk_diff"), ]
  tb <- tb[tb$estimate_type %in% c("rmst", "risk_diff"), ]
  expect_identical(nrow(ta), 4L)
  expect_identical(ta$term, tb$term)
  expect_equal(ta$estimate, tb$estimate, tolerance = 1e-5)
  expect_equal(ta$std.error, tb$std.error, tolerance = 1e-3)
  num <- function(x) {
    grep("^d(RMST|Risk)", names(as.data.frame(x)), value = TRUE)
  }
  expect_gt(length(num(a)), 0L)
  expect_identical(num(a), num(b))
  expect_match(
    paste(capture.output(print(a)), collapse = " "),
    "adjusted by g-computation from the fitted model"
  )
})


test_that("a spline and an ancillary covariate are refitted by the bootstrap", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  Surv <- survival::Surv
  d <- fs_lung()
  # A formula out of reach of formula(fit), as a function leaves it.
  fits <- (function() {
    f <- Surv(time, status) ~ age + sex
    list(
      flexsurv::flexsurvspline(f, data = d, k = 1),
      flexsurv::flexsurvreg(
        f,
        anc = list(shape = ~sex),
        data = d,
        dist = "weibull"
      )
    )
  })()
  for (fit in fits) {
    set.seed(2)
    r <- broom::tidy(table_regression(
      fit,
      show_columns = c("b", "rmst", "risk_diff"),
      tau = 365,
      at_time = 365,
      boot_n = 4
    ))
    pts <- fs_points(fit)
    for (k in c("rmst", "risk_diff")) {
      x <- r[r$estimate_type == k, ]
      expect_identical(x$term, pts$term)
      expect_equal(
        x$estimate,
        if (k == "rmst") pts$rmst else pts$risk,
        tolerance = 1e-8
      )
      expect_true(all(is.finite(x$std.error) & x$std.error > 0))
    }
  }
})


test_that("levels the fit dropped, and a transformed term", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  d <- fs_lung()
  d$sex <- factor(d$sex, levels = c("m", "f", "none"))
  # flexsurv warns of its own starting values, with the empty level.
  fit <- suppressWarnings(flexsurv::flexsurvreg(
    Surv(time, status) ~ stats::poly(age, 2) + sex,
    data = d,
    dist = "weibull"
  ))
  pts <- fs_points(fit)
  expect_identical(pts$term, c("age", "sexf"))
  expect_identical(attr(pts, "skipped_terms"), character(0))
  # The basis of poly() is that of the fit, on any rows.
  v <- .flexsurv_estimand_view(fit)
  all_rows <- .flexsurv_row_pars(v, d)
  expect_equal(
    .flexsurv_row_pars(v, d[1:9, ])$scale,
    all_rows$scale[1:9],
    tolerance = 1e-10
  )
})


test_that("the AME of a flexsurvreg is refused with its reason", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  d <- fs_lung()
  fit <- flexsurv::flexsurvreg(
    survival::Surv(time, status) ~ sex,
    data = d,
    dist = "weibull"
  )
  why <- "extrapolates beyond the follow-up and can be infinite"
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    why,
    class = "spicy_invalid_input"
  )
  lin <- lm(time ~ sex, data = d)
  expect_warning(
    table_regression(list(lin, fit), show_columns = c("b", "ame")),
    why,
    class = "spicy_fallback"
  )
})


test_that("what the columns of a flexsurvreg refuse", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  d <- fs_lung()
  d$t0 <- 0
  d$h <- 1e-5
  d$last <- 2000
  f <- Surv(time, status) ~ sex
  ask <- function(m, ...) {
    table_regression(m, show_columns = c("b", "risk_diff"), at_time = 365, ...)
  }
  refused <- function(m, msg) {
    expect_error(ask(m), msg, fixed = TRUE, class = "spicy_invalid_input")
  }
  refused(
    flexsurv::flexsurvreg(f, data = d, bhazard = h, dist = "weibull"),
    "a `flexsurvreg` fit with background hazards (`bhazard`)."
  )
  dead <- d[d$status == 2, ]
  refused(
    flexsurv::flexsurvreg(
      Surv(time, status) ~ sex,
      data = dead,
      rtrunc = last,
      dist = "weibull"
    ),
    "a `flexsurvreg` fit with right truncation (`rtrunc`)."
  )
  own <- list(
    name = "myexp",
    pars = "rate",
    location = "rate",
    transforms = c(log),
    inv.transforms = c(exp),
    inits = function(t) 1 / mean(t)
  )
  refused(
    flexsurv::flexsurvreg(
      f,
      data = d,
      dist = own,
      dfns = list(d = stats::dexp, p = stats::pexp)
    ),
    "a `flexsurvreg` fit with a user-defined distribution."
  )
  refused(
    flexsurv::flexsurvreg(
      Surv(t0, time, status) ~ sex,
      data = d,
      dist = "weibull"
    ),
    "right-censored single-record data"
  )
  # An argument of the call that is out of reach, or no longer the same.
  local_method <- function(meth) {
    flexsurv::flexsurvreg(f, data = d, dist = "weibull", method = meth)
  }
  refused(local_method("Nelder-Mead"), "which its call does not allow here")
  bk <- log(c(5, 1000))
  fit <- flexsurv::flexsurvspline(f, data = d, k = 1, bknots = bk)
  bk <- log(c(5, 700))
  refused(fit, "has another log-likelihood")
  # The data changed since the fit.
  fit <- flexsurv::flexsurvreg(f, data = d, dist = "weibull")
  d$sex <- rev(d$sex)
  refused(fit, "`sex` is not the one the model was fitted on")
})
