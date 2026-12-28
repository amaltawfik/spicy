# RMST-difference and risk-difference columns of an rms::cph() fit: the
# coxph() of its own call, held at the coefficients of the cph, then the
# engine of a coxph fit (R/regression_survival_estimands.R).

cph_lung <- function() {
  d <- survival::lung
  d$sex <- factor(d$sex, labels = c("m", "f"))
  d$ecog <- factor(pmin(d$ph.ecog, 2))
  d$w <- rep(c(0.5, 2, 1.5), length.out = nrow(d))
  d
}

cph_points <- function(fit, tau = 365, at = 365) {
  .coxph_estimand_points(fit, .coxph_estimand_data(fit), TRUE, TRUE, tau, at)
}


test_that("the twin of a cph is the fit, and its columns are those of coxph", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  cph <- rms::cph
  strat <- rms::strat
  Surv <- survival::Surv
  strata <- survival::strata
  # `eps`: cph() stops at 1e-4 by default, short of coxph().
  d <- cph_lung()
  pairs <- list(
    additive = list(
      cph(Surv(time, status) ~ age + sex + ecog, d, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age + sex + ecog, d)
    ),
    interaction = list(
      cph(Surv(time, status) ~ age * sex + ecog, d, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age * sex + ecog, d)
    ),
    strat = list(
      cph(Surv(time, status) ~ age + ecog + strat(sex), d, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age + ecog + strata(sex), d)
    ),
    weights = list(
      cph(Surv(time, status) ~ age + sex, d, weights = w, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age + sex, d, weights = w)
    ),
    subset = list(
      cph(Surv(time, status) ~ age + sex, d, subset = age > 50, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age + sex, d, subset = age > 50)
    ),
    offset = list(
      cph(Surv(time, status) ~ sex + offset(0.02 * age), d, eps = 1e-8),
      survival::coxph(Surv(time, status) ~ sex + offset(0.02 * age), d)
    ),
    breslow = list(
      cph(Surv(time, status) ~ age + sex, d, method = "breslow", eps = 1e-8),
      survival::coxph(Surv(time, status) ~ age + sex, d, ties = "breslow")
    )
  )
  for (nm in names(pairs)) {
    fit <- pairs[[nm]][[1L]]
    twin <- .cph_estimand_twin(fit, "M1")
    expect_equal(unname(coef(twin)), unname(coef(fit)), info = nm)
    expect_equal(twin$loglik[2L], fit$loglik[2L], tolerance = 1e-8, info = nm)
    a <- cph_points(twin)
    b <- cph_points(pairs[[nm]][[2L]])
    expect_gt(nrow(a), 0L)
    expect_identical(a$term, b$term, info = nm)
    expect_lt(max(abs(a$rmst - b$rmst)), 1e-3)
    expect_lt(max(abs(a$risk - b$risk)), 1e-5)
  }
})


test_that("the risk difference of a cph is that of rms::survest()", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  rcs <- rms::rcs
  Surv <- survival::Surv
  d <- cph_lung()
  # Rows with a missing `ecog` are left out of the fit, and rcs() placed
  # its knots before they were: the twin keeps the knots of the fit.
  fit <- rms::cph(
    Surv(time, status) ~ rcs(age, 4) + sex + ecog,
    data = d,
    x = TRUE,
    y = TRUE,
    surv = TRUE
  )
  expect_gt(sum(is.na(d$ecog)), 0L)
  pts <- cph_points(.cph_estimand_twin(fit, "M1"))
  expect_identical(pts$term, c("age", "sexf", "ecog1", "ecog2"))
  used <- d[!is.na(d$ecog), ]
  risk <- function(v, level) {
    nd <- used
    nd[[v]][] <- level
    risk_of(nd)
  }
  risk_of <- function(nd) {
    s <- rms::survest(fit, nd, times = 365, se.fit = FALSE, conf.int = FALSE)
    1 - mean(s$surv)
  }
  expect_equal(
    pts$risk,
    c(
      risk("age", used$age + 1) - risk_of(used),
      risk("sex", "f") - risk("sex", "m"),
      risk("ecog", "1") - risk("ecog", "0"),
      risk("ecog", "2") - risk("ecog", "0")
    ),
    tolerance = 1e-6
  )
  # The RMST, integrated on the curves of survival::survfit() for a cph.
  rmst <- function(level) {
    nd <- used
    nd$sex[] <- level
    sf <- survival::survfit(fit, newdata = nd, se.fit = FALSE)
    k <- sf$time <= 365
    s <- rowMeans(rbind(1, as.matrix(sf$surv)[k, ]))
    sum(s * diff(c(0, sf$time[k], 365)))
  }
  expect_equal(pts$rmst[2L], rmst("f") - rmst("m"), tolerance = 1e-6)
})


test_that("the table of a cph has the columns, the headers and the note", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- cph_lung()
  fit <- rms::cph(
    survival::Surv(time, status) ~ age + sex,
    data = d,
    x = TRUE,
    y = TRUE,
    eps = 1e-8
  )
  cox <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  tab <- function(m, ...) {
    set.seed(3)
    table_regression(
      m,
      show_columns = c("b", "rmst", "rmst_se", "risk_diff", "risk_diff_p"),
      tau = 365,
      at_time = 365,
      boot_n = 15,
      ...
    )
  }
  a <- tab(fit)
  b <- tab(cox)
  da <- as.data.frame(a)
  db <- as.data.frame(b)
  num <- grep("^d(RMST|Risk)", names(da), value = TRUE)
  expect_gt(length(num), 0L)
  expect_identical(num, grep("^d(RMST|Risk)", names(db), value = TRUE))
  # Same seed, same rows drawn, same refits.
  ra <- broom::tidy(a)
  rb <- broom::tidy(b)
  ra <- ra[ra$estimate_type %in% c("rmst", "risk_diff"), ]
  rb <- rb[rb$estimate_type %in% c("rmst", "risk_diff"), ]
  expect_identical(nrow(ra), 4L)
  expect_identical(ra$term, rb$term)
  expect_equal(ra$estimate, rb$estimate, tolerance = 1e-5)
  expect_equal(ra$std.error, rb$std.error, tolerance = 1e-5)
  note <- "adjusted by g-computation from the fitted model"
  expect_match(paste(capture.output(print(a)), collapse = " "), note)

  # Under `vcov = "CR0"` the bootstrap draws the clusters, as for coxph.
  d$g <- rep(1:38, 6)
  fit <- rms::cph(
    survival::Surv(time, status) ~ age + sex,
    data = d,
    x = TRUE,
    y = TRUE,
    eps = 1e-8
  )
  cox <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  se <- function(m) {
    s <- broom::tidy(tab(m, vcov = "CR0", cluster = ~g))
    s$std.error[s$estimate_type == "rmst"]
  }
  s1 <- se(fit)
  expect_length(s1, 2L)
  expect_equal(s1, se(cox), tolerance = 1e-5)
  expect_gt(max(abs(s1 / ra$std.error[ra$estimate_type == "rmst"] - 1)), 0.01)
})


test_that("a cph that left rms::strat() out of its fit says so", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  Surv <- survival::Surv
  strat <- rms::strat
  d <- cph_lung()
  fit <- rms::cph(Surv(time, status) ~ age + rms::strat(sex), d)
  # The model is the one without the term.
  expect_equal(
    fit$loglik,
    rms::cph(Surv(time, status) ~ age, d)$loglik,
    tolerance = 1e-10
  )
  expect_warning(
    tab <- table_regression(fit),
    "left `rms::strat()` out of the fit: the model is not stratified.",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_s3_class(tab, "spicy_regression_table")
  # The estimands say it in their refusal, and there only.
  expect_no_warning(expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 365),
    "left `rms::strat()` out of the fit",
    fixed = TRUE,
    class = "spicy_invalid_input"
  ))
  # Without the prefix the strata are in the fit.
  expect_no_warning(
    table_regression(rms::cph(Surv(time, status) ~ age + strat(sex), d))
  )
})


test_that("what the columns of a cph refuse", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  d <- cph_lung()
  d$t0 <- 0
  f <- survival::Surv(time, status) ~ age + sex
  fit <- rms::cph(f, data = d, x = TRUE, y = TRUE)
  g <- d$g <- rep(1:38, 6)
  cluster <- rms::cluster
  strat <- rms::strat
  ask <- function(m, ...) {
    table_regression(m, show_columns = c("b", "rmst"), tau = 365, ...)
  }
  own <- list(
    rms::robcov(fit, g),
    rms::bootcov(fit, B = 5),
    rms::cph(survival::Surv(time, status) ~ sex + cluster(g), data = d)
  )
  for (m in own) {
    expect_error(
      ask(m),
      "a `cph` fit with the variance of `robcov()`, `bootcov()` or `cluster()`.",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    ask(list(A = fit, B = rms::robcov(fit, g)), boot_n = 5),
    "`cluster()` (B).",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    ask(rms::cph(
      survival::Surv(time, status) ~ age + strat(sex) + strat(ecog),
      data = d
    )),
    "need a single `strat()` term.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # Two strata again, one of them written with its prefix.
  expect_error(
    ask(rms::cph(
      survival::Surv(time, status) ~ age + strat(sex) + rms::strat(ecog),
      data = d
    )),
    "need a single `strat()` term.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # A start-stop response has the refusal of coxph.
  expect_error(
    ask(rms::cph(survival::Surv(t0, time, status) ~ age + sex, data = d)),
    "right-censored single-record data",
    class = "spicy_invalid_input"
  )
  # The data changed since the fit, then gone.
  d$age <- rev(d$age)
  expect_error(
    ask(fit),
    "log-likelihood of the fit",
    class = "spicy_invalid_input"
  )
  d <- NULL
  expect_error(ask(fit), "`data = d`", class = "spicy_invalid_input")
  # The other rms fits have no such columns.
  expect_error(
    ask(rms::ols(mpg ~ wt, data = mtcars)),
    "not available for this model class (`ols`)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})
