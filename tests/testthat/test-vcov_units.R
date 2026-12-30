# The standard errors of a table do not depend on the units of the predictors:
# an income of mean 3u and standard deviation u gives the same B * u, SE * u, p
# and AME * u at every u. The variances of nnet, MASS, pscl, flexsurv, maxLik,
# survey, glmmTMB and lme4 do not hold to it, most of them without a word
# (R/vcov_fit.R). The oracles are not spicy's: the same model in units of 1,
# ordinal::clm() and survival::survreg(), whose second derivatives are
# analytic, lme4 against glmmTMB, and log-likelihoods written here and
# differentiated by numDeriv.

vu_data <- function(n = 400L) {
  withr::with_seed(35L, {
    d <- data.frame(
      z = stats::rnorm(n),
      x2 = stats::rnorm(n),
      f = factor(sample(c("a", "b", "c"), n, TRUE)),
      w = sample(1:3, n, TRUE),
      off = stats::runif(n, -0.5, 0.5),
      id = factor(rep(seq_len(n / 8L), 8L))
    )
    eta <- 0.5 * d$z - 0.3 * d$x2 + 0.6 * (d$f == "b") + d$off
    d$ord <- cut(
      eta + stats::rlogis(n),
      c(-Inf, -1, 0.5, 2, Inf),
      labels = c("none", "low", "mid", "high"),
      ordered_result = TRUE
    )
    u <- cbind(0, 0.6 * d$z, -0.4 * d$z + 0.5 * d$x2) +
      matrix(-log(-log(stats::runif(3L * n))), n)
    d$nom <- factor(c("A", "B", "C")[max.col(u)])
    mu <- exp(0.6 + 0.3 * d$z)
    d$count <- ifelse(
      stats::runif(n) < stats::plogis(-0.7 + 0.5 * d$z),
      0,
      stats::rnbinom(n, mu = mu, size = 2)
    )
    a <- stats::rnorm(n / 8L, sd = 0.6)[d$id]
    d$events <- stats::rpois(n, mu * exp(a))
    d$bin <- stats::rbinom(n, 1L, stats::plogis(eta + a))
    b <- stats::rnorm(n / 8L, sd = 0.5)[d$id]
    d$score <- 1 + 0.4 * d$z + a + b * d$z + stats::rnorm(n, sd = 0.8)
    d$time <- exp(1 + 0.3 * d$z - 0.2 * d$x2 + 0.6 * stats::rlogis(n))
    d$status <- stats::rbinom(n, 1L, 0.7)
    e <- stats::rnorm(n)
    d$seen <- 0.3 + 0.5 * d$z + 0.8 * d$x2 + e > 0
    d$wage <- 1 + 0.7 * d$z + 0.5 * e + stats::rnorm(n, sd = 0.8)
    d
  })
}

# The data with the income in units of `u`.
vu_in <- function(d, u) {
  d$income <- u * (3 + d$z)
  d
}

# The rows of the table of `fit`, those of the income brought to units of 1.
# A correlation has no unit.
vu_rows <- function(fit, u, ...) {
  td <- as.data.frame(broom::tidy(table_regression(fit, ...)))
  if ("ame" %in% list(...)$show_columns) {
    expect_true("AME" %in% td$estimate_type)
  }
  k <- ifelse(grepl("income", td$term) & !grepl("::cor", td$term), u, 1)
  data.frame(
    row = paste(td$outcome_level, td$term, td$estimate_type),
    b = td$estimate * k,
    se = td$std.error * k,
    low = td$conf.low * k,
    high = td$conf.high * k,
    p = td$p.value
  )
}

# The table of `model(d)` in each of the `units` is that in units of 1.
# `fitted`: the largest gap of the estimates, in standard errors, where the
# optimizer stops. The variances of a random effect have no p-value.
expect_unit_free <- function(model, d, units, ..., fitted = 0.01, tol = 5e-3) {
  one <- vu_rows(model(vu_in(d, 1)), 1, ...)
  expect_true(any(grepl("income", one$row)))
  expect_false(anyNA(one$se))
  for (u in units) {
    at <- vu_rows(model(vu_in(d, u)), u, ...)
    expect_identical(at$row, one$row)
    expect_lt(max(abs(at$b - one$b) / one$se), fitted)
    expect_lt(max(abs(at$se / one$se - 1)), tol)
    ends <- abs(at[c("low", "high")] - one[c("low", "high")]) / one$se
    expect_lt(max(ends), fitted + 2 * tol)
    expect_identical(is.na(at$p), is.na(one$p))
    expect_lt(max(abs(at$p - one$p), na.rm = TRUE), tol)
  }
}

VU_AME <- c("b", "se", "p", "ame", "ame_se")

# ---- polr --------------------------------------------------------------------

test_that("polr: the same table in every unit, weights and offset", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  model <- function(d) {
    MASS::polr(ord ~ income + x2 + f + offset(off), data = d, weights = w)
  }
  # vcov() of MASS: half the standard error at 1000, an error at 1e5.
  expect_unit_free(model, d, c(1000, 1e5), show_columns = VU_AME)
  expect_unit_free(
    model,
    d,
    1000,
    vcov = "CR1",
    cluster = d$id,
    show_columns = VU_AME
  )
})

test_that("polr: the same profile intervals in every unit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("broom")
  model <- function(d) MASS::polr(ord ~ income + x2, data = d)
  # confint() of MASS steps by the standard errors of its vcov().
  expect_unit_free(model, vu_data(), 1e5, ci_method = "profile")
})

test_that("polr: the variance of clm(), five links, in thousands", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- vu_data()
  u <- 1000
  # The likelihood of polr() differs from that of clm() by the cut-points, held
  # within 100 of the linear predictor: the cauchit link alone leaves a
  # probability beyond (0.003).
  X <- cbind(3 + d$z, d$x2, d$f == "b", d$f == "c")
  held <- function(b) {
    eta <- drop(X %*% b[1:4]) + d$off
    below <- function(k) {
      stats::pcauchy(pmin(pmax(c(-Inf, b[5:7], Inf)[k] - eta, -100), 100))
    }
    k <- as.integer(d$ord)
    sum(d$w * log(below(k + 1L) - below(k)))
  }
  links <- c(
    logistic = "logit",
    probit = "probit",
    loglog = "loglog",
    cloglog = "cloglog",
    cauchit = "cauchit"
  )
  s <- c(u, 1, 1, 1)
  for (k in names(links)) {
    clm <- ordinal::clm(
      ord ~ income + x2 + f + offset(off),
      data = vu_in(d, 1),
      weights = w,
      link = links[[k]]
    )
    # From the estimates of clm(), where polr() stays.
    fit <- MASS::polr(
      ord ~ income + x2 + f + offset(off),
      data = vu_in(d, u),
      weights = w,
      start = c(clm$beta / s, clm$alpha),
      method = k
    )
    se <- sqrt(diag(.fit_vcov(fit)))
    se[1:4] <- se[1:4] * s
    ref <- if (k == "cauchit") {
      at <- c(fit$coefficients * s, fit$zeta)
      V <- solve(-numDeriv::hessian(held, unname(at)))
      dimnames(V) <- list(names(at), names(at))
      V
    } else {
      stats::vcov(clm)
    }
    expect_lt(max(abs(se / sqrt(diag(ref))[names(se)] - 1)), 1e-3)
  }
})

# ---- multinom ----------------------------------------------------------------

test_that("multinom: the same table in every unit, weights", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  model <- function(d) {
    nnet::multinom(nom ~ income + x2, data = d, weights = w, trace = FALSE)
  }
  # vcov() of nnet: a third of the standard error from 1000 on.
  expect_unit_free(model, d, c(1000, 1e5), show_columns = VU_AME)
  expect_unit_free(
    model,
    d,
    1000,
    vcov = "CR1",
    cluster = d$id,
    show_columns = VU_AME
  )
})

test_that("multinom: the information of the likelihood written by hand", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("numDeriv")
  d <- vu_data()
  u <- 1000
  fit <- nnet::multinom(
    nom ~ income + x2,
    data = vu_in(d, u),
    weights = w,
    Hess = TRUE,
    trace = FALSE
  )
  X <- cbind(1, 3 + d$z, d$x2)
  s <- rep(c(1, u, 1), 2L)
  loglik <- function(b) {
    eta <- cbind(0, X %*% matrix(b, 3L))
    chosen <- eta[cbind(seq_len(nrow(d)), as.integer(d$nom))]
    sum(d$w * (chosen - log(rowSums(exp(eta)))))
  }
  H <- -numDeriv::hessian(loglik, as.vector(t(stats::coef(fit))) * s)
  se <- sqrt(diag(.fit_vcov(fit))) * s
  expect_lt(max(abs(se / sqrt(diag(solve(H))) - 1)), 1e-3)
  # The Hessian of nnet, and the one of a fit that keeps none.
  bare <- fit
  bare$Hessian <- NULL
  expect_lt(max(abs(sqrt(diag(.fit_vcov(bare))) * s / se - 1)), 1e-6)
  # Two categories: a logistic regression.
  two <- nnet::multinom(bin ~ income + x2, data = vu_in(d, u), trace = FALSE)
  logit <- stats::glm(bin ~ income + x2, stats::binomial(), vu_in(d, 1))
  se <- sqrt(diag(.fit_vcov(two))) * c(1, u, 1)
  expect_lt(max(abs(se / sqrt(diag(stats::vcov(logit))) - 1)), 1e-3)
})

test_that("multinom: aliased columns keep the variance of nnet, in every unit", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- vu_data()
  # A cell without rows, whose column is 0, and a column given twice.
  d$g <- factor(ifelse(d$f == "b" | d$bin == 1L, "r", "s"))
  variance <- function(u, vcov) {
    fit <- nnet::multinom(
      nom ~ income + x2 + I(2 * x2) + f * g,
      data = vu_in(d, u),
      maxit = 500,
      trace = FALSE
    )
    diag(vcov(fit)) * ifelse(fit$coefnames == "income", u^2, 1)
  }
  nnet <- variance(1, stats::vcov)
  expect_identical(sum(nnet < 1e-10), 2L)
  expect_lt(max(abs(variance(1, .fit_vcov) - nnet)), 1e-8)
  own <- variance(1000, .fit_vcov)
  expect_lt(max(abs(own - nnet) / pmax(nnet, 1e-6)), 1e-2)
})

# ---- zeroinfl and hurdle -----------------------------------------------------

test_that("zeroinfl and hurdle: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  # vcov() of pscl at 1000: negative variances, and standard errors 10 to 70
  # percent away.
  for (model in list(
    function(d) {
      pscl::zeroinfl(count ~ income + x2 | income, data = d, weights = w)
    },
    function(d) {
      pscl::hurdle(count ~ income + x2 | income, data = d, weights = w)
    }
  )) {
    expect_unit_free(model, d, 1000, show_columns = VU_AME)
    expect_unit_free(
      model,
      d,
      1000,
      vcov = "CR1",
      cluster = d$id,
      show_columns = VU_AME
    )
  }
})

test_that("zeroinfl and hurdle: the information of the likelihood by hand", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  skip_if_not_installed("numDeriv")
  d <- vu_data()
  u <- 1000
  X <- cbind(1, 3 + d$z)
  y <- d$count
  s <- c(1, u, 1, u)
  # Counts (mu, theta) and probability of the zero part at the parameters `b`.
  parts <- function(b) {
    mu <- exp(drop(X %*% b[1:2]))
    list(
      p = stats::plogis(drop(X %*% b[3:4])),
      f = stats::dnbinom(y, size = exp(b[5]), mu = mu),
      none = stats::dnbinom(0, size = exp(b[5]), mu = mu)
    )
  }
  expect_by_hand <- function(model, loglik, ...) {
    fit <- model(
      count ~ income,
      data = vu_in(d, u),
      weights = w,
      dist = "negbin",
      ...
    )
    b <- unname(c(stats::coef(fit) * s, log(fit$theta)))
    V <- solve(-numDeriv::hessian(loglik, b))
    se <- sqrt(diag(.fit_vcov(fit))) * s
    expect_lt(max(abs(se / sqrt(diag(V))[1:4] - 1)), 1e-3)
  }
  expect_by_hand(pscl::zeroinfl, function(b) {
    m <- parts(b)
    sum(d$w * log((y == 0) * m$p + (1 - m$p) * m$f))
  })
  expect_by_hand(pscl::hurdle, function(b) {
    m <- parts(b)
    sum(d$w * log(ifelse(y == 0, 1 - m$p, m$p * m$f / (1 - m$none))))
  })
  # A zero part of counts censored at 1: P(0) = exp(-mu).
  expect_by_hand(
    pscl::hurdle,
    function(b) {
      m <- parts(b)
      p <- 1 - exp(-exp(drop(X %*% b[3:4])))
      sum(d$w * log(ifelse(y == 0, 1 - p, p * m$f / (1 - m$none))))
    },
    zero.dist = "poisson"
  )
})

# ---- flexsurvreg -------------------------------------------------------------

test_that("flexsurvreg: the standard errors of survreg(), in thousands", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  d <- vu_data()
  u <- 1000
  f <- survival::Surv(time, status) ~ income + x2
  terms <- c("income", "x2")
  # flexsurv writes the second derivatives of the Weibull and leaves those of
  # the log-logistic to optim(): its standard errors were 5 percent and two
  # thirds away.
  for (dist in c("weibull", "llogis")) {
    fit <- suppressWarnings(
      flexsurv::flexsurvreg(f, data = vu_in(d, u), dist = dist)
    )
    ref <- survival::survreg(
      f,
      data = vu_in(d, 1),
      dist = c(weibull = "weibull", llogis = "loglogistic")[[dist]]
    )
    td <- as.data.frame(broom::tidy(table_regression(fit)))
    td <- td[match(terms, td$term), ]
    se <- sqrt(diag(stats::vcov(ref)))[terms]
    gap <- (td$estimate * c(u, 1) - stats::coef(ref)[terms]) / se
    expect_lt(max(abs(gap)), 0.01)
    expect_lt(max(abs(td$std.error * c(u, 1) / se - 1)), 1e-3)
  }
})

# ---- selection ---------------------------------------------------------------

test_that("selection: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("broom")
  d <- vu_data()
  # maxLik gives infinite variances when the eigenvalues span 1e12.
  ml <- function(d) {
    sampleSelection::selection(seen ~ income + x2, wage ~ income, data = d)
  }
  expect_unit_free(ml, d, 1e5)
})

test_that("a selection fit in two steps on a calendar year", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- vu_data()
  d$years <- 3 * d$z
  d$year <- 2015 + d$years
  # maxLik gives the probit on the year infinite variances. All but the two
  # intercepts, those of the year 0, are compared.
  two <- function(f, g) {
    sampleSelection::selection(f, g, data = d, method = "2step")
  }
  far <- two(seen ~ year + x2, wage ~ year)
  near <- two(seen ~ years + x2, wage ~ years)
  se <- sqrt(diag(stats::vcov(near)))[1:6]
  expect_lt(max(abs(sqrt(diag(.fit_vcov(near)))[1:6] / se - 1)), 1e-6)
  at <- c(2L, 3L, 5L, 6L)
  expect_lt(max(abs(sqrt(diag(.fit_vcov(far)))[at] / se[at] - 1)), 1e-3)
  # A treatment-effects fit in two steps has a variance for its probit alone.
  far <- sampleSelection::heckitTfit(seen ~ year + x2, wage ~ year, data = d)
  near <- sampleSelection::heckitTfit(seen ~ years + x2, wage ~ years, data = d)
  se <- sqrt(diag(stats::vcov(near)))[1:3]
  own <- sqrt(diag(.fit_vcov(far)))
  expect_lt(max(abs(own[2:3] / se[2:3] - 1)), 1e-3)
  expect_true(all(is.na(own[-(1:3)])))
})

# ---- svyolr ------------------------------------------------------------------

test_that("svyolr: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  model <- function(d) {
    survey::svyolr(
      ord ~ income + x2,
      design = survey::svydesign(~id, weights = ~w, data = d)
    )
  }
  # survey differentiates as MASS does: 12 percent away at 300. Beyond, its
  # fit stops on an error.
  expect_unit_free(
    model,
    d,
    300,
    show_columns = VU_AME,
    fitted = 0.1,
    tol = 0.01
  )
})

# ---- A singular information --------------------------------------------------

test_that("a singular information has no inverse, and the table says so", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  H <- diag(c(1, 1e12, 1e-12))
  expect_lt(max(abs(.inverse_information(H) %*% H - diag(3))), 1e-12)
  expect_true(all(is.na(.inverse_information(matrix(1, 2, 2)))))
  fit <- MASS::polr(ord ~ income, data = vu_in(vu_data(), 1))
  local_mocked_bindings(.polr_information = function(fit) {
    nm <- c(names(fit$coefficients), names(fit$zeta))
    matrix(1, length(nm), length(nm), dimnames = list(nm, nm))
  })
  expect_warning(
    table_regression(fit),
    "Singular information matrix of a `polr` fit \\(outcome: ord\\)",
    class = "spicy_undefined_stat"
  )
  expect_error(
    table_regression(fit, vcov = "HC0"),
    "The information matrix of the model is singular",
    class = "spicy_unsupported_vcov"
  )
})
