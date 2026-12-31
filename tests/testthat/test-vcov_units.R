# The standard errors of a table do not depend on the units of the predictors:
# an income of mean 3u and standard deviation u gives the same B * u, SE * u, p
# and AME * u at every u. The variances of nnet, MASS, mclogit, pscl, flexsurv,
# betareg, maxLik, survey, glmmTMB and lme4 do not hold to it, most of them
# without a word (R/vcov_fit.R). The oracles are not spicy's: the same model in
# units of 1, ordinal::clm() and survival::survreg(), whose second derivatives
# are analytic, lme4 against glmmTMB, and log-likelihoods written here and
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
    m <- stats::plogis(0.4 * d$z)
    latent <- 1.4 * stats::rbeta(n, 6 * m, 6 * (1 - m)) - 0.2
    d$share <- pmin(pmax(latent, 0), 1)
    d
  })
}

# The data with the income in units of `u`.
vu_in <- function(d, u) {
  d$income <- u * (3 + d$z)
  d
}

# The rows of the table of `fit`, those of the income and of its square brought
# to units of 1. A correlation has no unit.
vu_rows <- function(fit, u, ...) {
  td <- as.data.frame(broom::tidy(table_regression(fit, ...)))
  if ("ame" %in% list(...)$show_columns) {
    expect_true("ame" %in% td$estimate_type)
  }
  power <- grepl("income", td$term) + grepl("income^2", td$term, fixed = TRUE)
  k <- ifelse(grepl("::cor", td$term), 1, u^power)
  data.frame(
    row = paste(td$outcome_level, td$term, td$estimate_type),
    term = td$term,
    b = td$estimate * k,
    se = td$std.error * k,
    low = td$conf.low * k,
    high = td$conf.high * k,
    p = td$p.value
  )
}

# The table of `model(d)` in each of the `units` is that in units of 1.
# `fitted`: the largest gap of the estimates, in standard errors, where the
# optimizer stops. `bare`: the terms a fit leaves without a standard error. The
# variances of a random effect have no p-value.
expect_unit_free <- function(
  model,
  d,
  units,
  ...,
  fitted = 0.01,
  tol = 5e-3,
  bare = character()
) {
  one <- vu_rows(model(vu_in(d, 1)), 1, ...)
  expect_true(any(grepl("income", one$row)))
  expect_identical(one$term[is.na(one$se)], bare)
  told <- !one$term %in% bare
  for (u in units) {
    at <- vu_rows(model(vu_in(d, u)), u, ...)
    expect_identical(at$row, one$row)
    expect_identical(is.na(at$se), is.na(one$se))
    expect_identical(is.na(at$p), is.na(one$p))
    gap <- abs(at[c("b", "low", "high")] - one[c("b", "low", "high")]) / one$se
    expect_lt(max(gap$b[told]), fitted)
    expect_lt(max(gap[told, ]), fitted + 2 * tol)
    expect_lt(max(abs(at$se / one$se - 1)[told]), tol)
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
  expect_unit_free(model, d, 1000, show_columns = VU_AME)
  expect_unit_free(
    model,
    d,
    1e5,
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
  expect_unit_free(model, d, 1000, show_columns = VU_AME)
  expect_unit_free(
    model,
    d,
    1e5,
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

# ---- mblogit -----------------------------------------------------------------

test_that("mblogit: the same table in every unit, an income and its square", {
  skip_on_cran()
  skip_if_not_installed("mclogit")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  model <- function(d) {
    mclogit::mblogit(nom ~ income + I(income^2) + x2, data = d, trace = FALSE)
  }
  columns <- c(VU_AME, "ame_p")
  expect_unit_free(model, d, 1000, show_columns = columns)
  expect_unit_free(
    model,
    d,
    1000,
    vcov = "CR1",
    cluster = d$id,
    show_columns = columns
  )
})

# ---- plm ---------------------------------------------------------------------

test_that("plm: the cluster-robust table beside an income and its square", {
  skip_on_cran()
  skip_if_not_installed("plm")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  d$wave <- rep(1:8, each = 50L)
  model <- function(d) {
    plm::plm(
      score ~ income + I(income^2) + x2,
      data = d,
      index = c("id", "wave"),
      model = "pooling"
    )
  }
  # solve() stopped on the design.
  columns <- c(VU_AME, "ame_p")
  for (type in c("CR1", "CR2")) {
    expect_unit_free(model, d, 1000, vcov = type, show_columns = columns)
  }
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

test_that("flexsurvreg: the steps are short enough for a time in days", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  # The shape of a Gompertz multiplies the time. flexsurv writes the second
  # derivatives of its likelihood for data censored on the right.
  fit <- flexsurv::flexsurvreg(
    survival::Surv(time, status) ~ sex,
    data = survival::lung,
    dist = "gompertz"
  )
  own <- fit$opt$hessian
  H <- .rowwise_information(.flexsurv_rows(fit), fit$loglik)
  expect_lt(max(abs(.unit_diagonal(own) * (H - own))), 1e-3)
  # Steps of 1e-3 put it 0.74 standard errors off its maximum.
  expect_lt(.distance_left(fit), 0.1)
})

# ---- betareg -----------------------------------------------------------------

test_that("betareg, extended support: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  for (pkg in c("broom", "marginaleffects", "numDeriv", "statmod")) {
    skip_if_not_installed(pkg)
  }
  d <- vu_data()
  models <- list(
    given = function(d, control) {
      betareg::betareg(
        share ~ income + x2,
        data = d,
        dist = "xbeta",
        nu = 0.1,
        control = control
      )
    },
    estimated = function(d, control) {
      betareg::betareg(share ~ income + x2, data = d, control = control)
    }
  )
  for (fit in models) {
    control <- function(...) betareg::betareg.control(quad = 5, ...)
    b <- unlist(fit(vu_in(d, 1), control())$coefficients)
    # In large units the search goes wrong too, for the same steps. The fits are
    # made at the estimates of units of 1, without a search.
    model <- function(d) {
      u <- stats::sd(d$income) / stats::sd(d$z)
      start <- unname(b / replace(rep(1, length(b)), 2L, u))
      fit(d, control(start = start, maxit = 0))
    }
    own <- function(u) {
      sqrt(diag(stats::vcov(model(vu_in(d, u)))))[["income"]] * u
    }
    expect_gt(abs(own(1000) / own(1) - 1), 0.1)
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

test_that("betareg: the same table in every unit under `hessian = TRUE`", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  skip_if_not_installed("broom")
  d <- vu_data()
  d$share <- pmin(pmax(d$share, 0.02), 0.98)
  # The table had no standard error for an income in thousands.
  model <- function(d, ...) {
    betareg::betareg(
      share ~ income + x2,
      data = d,
      control = betareg::betareg.control(...)
    )
  }
  expect_unit_free(function(d) model(d, hessian = TRUE), d, c(1000, 1e5))
  # The information betareg writes for the others is kept as it is.
  fit <- model(vu_in(d, 1000))
  expect_identical(.fit_as_omit(fit), fit)
})

# ---- selection ---------------------------------------------------------------

test_that("selection: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- vu_data(200L)
  # maxLik gives infinite variances when the eigenvalues span 1e12. A fit in
  # two steps has no standard error for its error terms.
  bare <- list(
    ml = character(),
    "2step" = paste0("Error terms::", c("sigma", "rho"))
  )
  for (method in names(bare)) {
    model <- function(d) {
      sampleSelection::selection(
        seen ~ income + x2,
        wage ~ income,
        data = d,
        method = method
      )
    }
    expect_unit_free(
      model,
      d,
      1e6,
      show_columns = VU_AME,
      tol = 0.01,
      bare = bare[[method]]
    )
  }
})

test_that("selection: the same table for an outcome in intervals", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("broom")
  # A few rows: this fit is slow.
  d <- vu_data()[1:120, ]
  cuts <- c(-Inf, 0, 1, 2, 3, Inf)
  d$band <- cut(d$wage, cuts)
  d$band[!d$seen] <- NA
  model <- function(d) {
    sampleSelection::selection(
      seen ~ income + x2,
      band ~ income,
      data = d,
      boundaries = cuts
    )
  }
  expect_unit_free(model, d, 1e5)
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

# ---- glmmTMB, glmer and lmer -------------------------------------------------

test_that("glmmTMB: the same table in every unit", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  # The search of the maximum warns of points it cannot evaluate.
  random <- function(d) {
    suppressWarnings(glmmTMB::glmmTMB(
      bin ~ income + x2 + (1 | id),
      data = d,
      family = stats::binomial()
    ))
  }
  zeros <- function(d) {
    suppressWarnings(glmmTMB::glmmTMB(
      count ~ income + x2,
      ziformula = ~income,
      data = d,
      family = stats::poisson(),
      sparseX = c(cond = TRUE)
    ))
  }
  # glmmTMB called these Hessians positive definite, with a standard error 84
  # and 16 percent away.
  expect_unit_free(random, d, 1000, show_columns = VU_AME)
  expect_unit_free(zeros, d, 300)
  expect_unit_free(random, d, 1000, vcov = "CR1")
  # By REML, vcov() reads the precision of all the parameters: 35 percent away
  # at 300; at 1000 glmmTMB corrects its Hessian, not that precision.
  spread <- function(d) {
    suppressWarnings(glmmTMB::glmmTMB(
      score ~ income + (1 | id),
      dispformula = ~income,
      data = d,
      REML = TRUE
    ))
  }
  expect_unit_free(spread, d, c(300, 1000))
  # The test of the random part: the model without it, from the estimates of
  # the fit where glmmTMB cannot start from 0.
  lrt <- function(u) .null_lrt_glmmTMB(spread(vu_in(d, u)))$chi2
  one <- lrt(1)
  expect_gt(one, 1)
  expect_no_message(far <- lrt(1000))
  expect_lt(abs(far / one - 1), 1e-3)
})

test_that("the derivatives a glmmTMB fit keeps are used when they hold", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- vu_data()
  model <- function(u) {
    suppressWarnings(glmmTMB::glmmTMB(
      events ~ income + (1 | id),
      data = vu_in(d, u),
      family = stats::poisson()
    ))
  }
  near <- model(1)
  expect_identical(.fit_with_hessian(near)$sdr, near$sdr)
  # The user's fit and its TMB object are left as they were.
  far <- model(1000)
  own <- far$sdr$cov.fixed
  state <- .glmmTMB_state(far$obj$env)
  fixed <- .fit_with_hessian(far)
  expect_identical(far$sdr$cov.fixed, own)
  expect_identical(.glmmTMB_state(far$obj$env), state)
  expect_identical(dimnames(fixed$sdr$cov.fixed), dimnames(own))
  s <- c(1, 1000, 1)
  gap <- sqrt(diag(fixed$sdr$cov.fixed) / diag(near$sdr$cov.fixed)) * s - 1
  expect_lt(max(abs(gap)), 1e-3)
  # A fit read from a file.
  again <- .fit_with_hessian(unserialize(serialize(far, NULL)))
  expect_lt(
    max(abs(again$sdr$cov.fixed / fixed$sdr$cov.fixed - 1)),
    1e-6
  )
})

test_that("glmmTMB: the standard errors beside a variance at 0, in every unit", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("broom")
  d <- vu_data()
  # In units of 1e5, glmmTMB calls the Hessian not positive definite.
  tables <- lapply(c(1, 1e5), function(u) {
    fit <- suppressWarnings(glmmTMB::glmmTMB(
      count ~ income + (1 | f),
      data = vu_in(d, u),
      family = glmmTMB::nbinom2()
    ))
    expect_warning(
      rows <- vu_rows(fit, u),
      "Singular fit (Model 1)",
      fixed = TRUE
    )
    rows
  })
  one <- tables[[1L]]
  expect_identical(one$term[is.na(one$se)], "re::f::(Intercept)")
  expect_identical(is.na(tables[[2L]]$se), is.na(one$se))
  expect_lt(max(abs(tables[[2L]]$se / one$se - 1), na.rm = TRUE), 1e-3)
})

test_that("glmmTMB: the LR test of the random effects, in every unit", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- vu_data()
  tests <- lapply(c(1, 1e5), function(u) {
    d <- vu_in(d, u)
    model <- function(f) {
      suppressWarnings(glmmTMB::glmmTMB(f, d, stats::poisson()))
    }
    # In units of 1e5, glmmTMB calls the Hessian of the model without random
    # effects not positive definite, and gives it no log-likelihood.
    expect_identical(is.na(logLik(model(events ~ income))[1L]), u == 1e5)
    fit <- .fit_as_omit(model(events ~ income + (1 | id)))
    expect_no_warning(lrt <- .compute_null_model_lrt(fit))
    lrt
  })
  expect_gt(tests[[1L]]$chi2, 1)
  expect_equal(tests[[2L]]$chi2, tests[[1L]]$chi2, tolerance = 1e-4)
  expect_identical(tests[[2L]]$df, tests[[1L]]$df)
})

test_that("a glmmTMB fit whose Hessian says nothing better is left alone", {
  # What .fit_with_hessian() reads of a fit, for a quadratic criterion of
  # Hessian `H` on two coefficients of design `X`.
  fake <- function(H, V, pdHess, X = diag(2), gr = function(p) drop(H %*% p)) {
    env <- list2env(list(
      par = c(1, 1),
      data = list(X = X),
      parList = function(par) list(beta = unname(par))
    ))
    structure(
      list(
        modelInfo = list(REML = FALSE),
        fit = list(par = c(beta = 1, beta = 1)),
        sdr = list(cov.fixed = V, pdHess = pdHess),
        obj = list(env = env, gr = gr)
      ),
      class = "glmmTMB"
    )
  }
  H <- diag(c(1, 4))
  V <- diag(c(1, 0.25))
  sound <- fake(H, V, TRUE)
  expect_identical(.fit_with_hessian(sound), sound)
  # Not the inverse of H, or none at all with a clear maximum.
  for (fit in list(fake(H, 2 * V, TRUE), fake(H, V * NA, FALSE))) {
    fixed <- .fit_with_hessian(fit)$sdr
    expect_lt(max(abs(fixed$cov.fixed - V)), 1e-6)
    expect_true(fixed$pdHess)
  }
  # A flat likelihood, an aliased column, a gradient that cannot be evaluated.
  for (fit in list(
    fake(diag(c(1, 0)), V * NA, FALSE),
    fake(H, 2 * V, TRUE, X = cbind(c(1, 1), 0)),
    fake(H, 2 * V, TRUE, gr = function(p) stop("no longer"))
  )) {
    expect_identical(.fit_with_hessian(fit), fit)
  }
})

test_that("glmer: the same table in every unit, and that of glmmTMB", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  d <- vu_data()
  model <- function(d) {
    suppressWarnings(lme4::glmer(
      bin ~ income + x2 + (1 | id),
      data = d,
      family = stats::binomial()
    ))
  }
  expect_unit_free(model, d, 1000, show_columns = VU_AME)
  # The same likelihood, by Laplace's approximation.
  lme4 <- vu_rows(model(vu_in(d, 1000)), 1000)
  tmb <- glmmTMB::glmmTMB(
    bin ~ income + x2 + (1 | id),
    data = vu_in(d, 1),
    family = stats::binomial()
  )
  tmb <- vu_rows(tmb, 1)
  expect_identical(lme4$row, tmb$row)
  expect_lt(max(abs(lme4$se / tmb$se - 1)), 5e-3)
})

test_that("the derivatives a glmer fit keeps are used when they hold", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  d <- vu_data()
  model <- function(income) {
    d$income <- income
    suppressWarnings(
      lme4::glmer(bin ~ income + (1 | id), data = d, family = stats::binomial())
    )
  }
  near <- model(3 * d$z)
  expect_identical(.fit_with_hessian(near), near)
  # A calendar year: lme4 gives a tenth of the standard error of its slope.
  far <- model(2015 + 3 * d$z)
  was <- list(lme4::fixef(far), lme4::getME(far, "theta"), stats::fitted(far))
  se <- function(fit) sqrt(diag(as.matrix(.merMod_vcov(fit))))[[2L]]
  expect_lt(abs(se(.fit_with_hessian(far)) / se(near) - 1), 5e-3)
  # The user's fit is left as it was.
  now <- list(lme4::fixef(far), lme4::getME(far, "theta"), stats::fitted(far))
  expect_identical(now, was)
  # Without numDeriv, the fit is one that did not keep its Hessian.
  local({
    local_mocked_bindings(spicy_pkg_available = function(pkg) FALSE)
    expect_null(.fit_with_hessian(far)@optinfo$derivs$Hessian)
  })
  # A deviance that is not that of the fit says nothing of its Hessian.
  other <- far
  other@devcomp$cmp[["dev"]] <- 0
  expect_identical(.fit_with_hessian(other), other)
  other@optinfo$derivs <- NULL
  expect_identical(.fit_with_hessian(other), other)
  expect_identical(.merMod_re_sdcor_vcov(other), NA_character_)
  # Nor does one on which lme4 stops, at the estimates or before.
  linear <- lme4::lmer(score ~ z + (1 | id), data = d)
  local({
    stops <- function(...) stop("PIRLS loop resulted in NaN value")
    local_mocked_bindings(.merMod_devfun = function(fit) stops)
    expect_identical(.fit_with_hessian(far), far)
    local_mocked_bindings(.merMod_devfun = function(fit) NULL)
    expect_identical(.fit_with_hessian(far), far)
    expect_identical(.merMod_re_sdcor_vcov(linear), NA_character_)
  })
})

test_that("glmer: the deviance from the estimates is that of lme4", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  d <- vu_data()
  # The offset of the fit, by either way, counts beside the estimates.
  fits <- list(
    offset = lme4::glmer(
      events ~ z + offset(x2 / 10) + (1 | id),
      data = d,
      family = stats::poisson(),
      offset = off
    ),
    quadrature = lme4::glmer(
      bin ~ z + offset(off) + (1 | id),
      data = d,
      family = stats::binomial("probit"),
      nAGQ = 5L
    ),
    counts = lme4::glmer(
      cbind(bin, w - bin) ~ z + (1 | id),
      data = d,
      family = stats::binomial("cloglog"),
      offset = off
    )
  )
  gap <- vapply(
    fits,
    function(fit) {
      H <- .glmer_hessian(fit)
      own <- lme4::getME(.merMod_copy(fit), "devfun")
      local_mocked_bindings(.glmer_deviance = function(fit) own)
      max(abs(solve(.glmer_hessian(fit), H) - diag(nrow(H))))
    },
    numeric(1)
  )
  expect_lt(max(gap), 1e-3)
  # The same counts in every group, so a variance at 0: under a sqrt link, lme4
  # (2.1.0) stops where the coefficients are 0.
  same <- data.frame(y = c(1, 4, 2, 6), x = 0:3, g = gl(20, 4))
  fit <- suppressMessages(lme4::glmer(
    y ~ x + (1 | g),
    data = same,
    family = stats::poisson("sqrt")
  ))
  expect_true(lme4::isSingular(fit))
  expect_type(.glmer_deviance(fit), "closure")
})

test_that("lmer: the standard error of a random slope in every unit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("broom")
  d <- vu_data()
  # In large units lmer() stops before the maximum, with a warning: the fit is
  # made at that of the units of 1, brought to those of the data.
  theta <- lme4::getME(
    lme4::lmer(score ~ income + (income | id), data = vu_in(d, 1)),
    "theta"
  )
  stay <- function(fn, par, lower, upper, control) {
    list(par = par, fval = fn(par), convergence = 0L, message = "")
  }
  slope <- function(d) {
    u <- mean(d$income) / mean(3 + d$z)
    suppressWarnings(lme4::lmer(
      score ~ income + (income | id),
      data = d,
      start = theta / c(1, u, u),
      control = lme4::lmerControl(optimizer = stay, calc.derivs = FALSE)
    ))
  }
  expect_unit_free(slope, d, c(1e-3, 1000))
  # A structured covariance has parameters of its own.
  skip_if_not("getReCovs" %in% getNamespaceExports("lme4"))
  fit <- lme4::lmer(score ~ z + diag(z | id), data = d)
  expect_identical(.merMod_theta_size(fit), rep(1, length(fit@theta)))
})

# ---- Singular fits -----------------------------------------------------------

test_that("a random slope is not singular for its predictor's units", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("broom")
  # The variance of the slope falls with the square of the unit: the table
  # called the fit singular and left its rows without a standard error.
  lme <- function(d) {
    nlme::lme(score ~ income, random = ~ income | id, data = d)
  }
  expect_unit_free(lme, vu_data(), c(300, 1e5), fitted = 0.05, tol = 0.01)
  tmb <- function(d) {
    suppressWarnings(glmmTMB::glmmTMB(
      score ~ income + (income | id),
      data = d,
      REML = TRUE
    ))
  }
  expect_unit_free(tmb, vu_data(), 1000)
})

test_that("glmmTMB: a random slope on a calendar year is not singular", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  # The intercept is that of the year 0, whose correlation with the slope is
  # near -1.
  d <- vu_data()
  d$year <- 2015 + 5 * d$z
  near <- glmmTMB::glmmTMB(score ~ z + (z | id), data = d)
  back <- solve(cbind(c(1, 0), c(2015, 5)))
  V <- back %*% glmmTMB::VarCorr(near)$cond$id %*% t(back)
  rho <- stats::cov2cor(V)[1L, 2L]
  # The search starts at the maximum found on z, where glmmTMB warns of a
  # false convergence.
  far <- suppressWarnings(glmmTMB::glmmTMB(
    score ~ year + (year | id),
    data = d,
    start = list(
      beta = drop(back %*% glmmTMB::fixef(near)$cond),
      theta = c(log(diag(V)) / 2, rho / sqrt(1 - rho^2)),
      betadisp = glmmTMB::fixef(near)$disp
    )
  ))
  V <- glmmTMB::VarCorr(far)$cond$id / stats::sigma(far)^2
  expect_lt(stats::cov2cor(V)[1L, 2L], -0.9999)
  expect_true(.re_block_singular(V))
  expect_false(.glmmTMB_is_singular(far))
  expect_false(.glmmTMB_is_singular(near))
})

test_that("a random term is singular or not in every unit, from any origin", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nlme")
  d <- vu_data()
  n <- nrow(d)
  # `V`, the covariance of an intercept and a slope on z, for m + s * z.
  verdict <- function(V, m, s) {
    back <- solve(cbind(c(1, 0), c(m, s)))
    Z <- cbind(1, m + s * d$z)
    .re_block_singular(.re_standardized(back %*% V %*% t(back), Z))
  }
  for (x in list(c(0, 1), c(3e5, 1e5), c(3e-3, 1e-3), c(2015, 5))) {
    expect_false(verdict(diag(c(1, 0.25)), x[1L], x[2L]))
    expect_true(verdict(diag(c(1, 1e-9)), x[1L], x[2L]))
    expect_true(verdict(diag(c(1e-9, 1)), x[1L], x[2L]))
    expect_true(verdict(matrix(c(1, 0.5, 0.5, 0.25), 2L), x[1L], x[2L]))
  }
  # The designs of each engine: none for a term of indicators.
  d <- vu_in(d, 1000)
  tmb <- glmmTMB::glmmTMB(
    count ~ x2 + (f | id),
    ziformula = ~ (1 | f) + (f + income | id),
    data = d,
    family = stats::poisson(),
    doFit = FALSE
  )
  tmb <- list(obj = glmmTMB::fitTMB(tmb, doOptim = FALSE))
  expect_identical(.glmmTMB_re_designs(tmb, "cond"), list(NULL))
  Z <- .glmmTMB_re_designs(tmb, "zi")
  expect_null(Z[[1L]])
  X <- stats::model.matrix(~ f + income, d)
  expect_equal(Z[[2L]], X, ignore_attr = TRUE)
  clmm <- ordinal::clmm(
    ord ~ x2 + (1 | f) + (income | id),
    data = d,
    doFit = FALSE
  )
  Z <- .clmm_re_designs(clmm)
  expect_equal(Z[[1L]], cbind(1, d$income))
  expect_identical(Z[-1L], list(NULL))
  # A random intercept alone, whose design ordinal does not keep.
  wine <- ordinal::clmm(rating ~ temp + (1 | judge), data = ordinal::wine)
  expect_null(wine$Zt)
  expect_false(.clmm_is_singular(wine))
  # Two levels in an lme, whose blocks go from the outermost in.
  lme <- nlme::lme(
    pixel ~ day,
    data = transform(nlme::Pixel, day = 1000 * day),
    random = list(Dog = ~day, Side = ~1)
  )
  k <- vapply(lme$modelStruct$reStruct, function(x) ncol(as.matrix(x)), 1L)
  Z <- stats::setNames(.lme_re_designs(lme, k), names(k))
  expect_null(Z$Side)
  expect_equal(Z$Dog, cbind(1, 1000 * nlme::Pixel$day), ignore_attr = TRUE)
  expect_false(.lme_is_singular(lme))
  # A fit whose data are gone is read in their units.
  lme$data <- NULL
  lme$call$data <- quote(a_data_frame_that_does_not_exist)
  expect_identical(.lme_re_designs(lme, 1:2), list(NULL, NULL))
})

test_that("lme: the verdict by structure, for an income in thousands", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- vu_in(vu_data(), 1000)
  singular <- function(pd) {
    fit <- list(
      modelStruct = list(reStruct = nlme::reStruct(list(id = pd))),
      data = d,
      fitted = matrix(0, nrow(d), 1L, dimnames = list(rownames(d), NULL))
    )
    .lme_is_singular(structure(fit, class = "lme"))
  }
  # Effects kept independent: each variance in the unit of its predictor.
  apart <- function(v) nlme::pdDiag(diag(c(1, v)), ~income)
  expect_false(singular(apart(0.25e-6)))
  expect_true(singular(apart(1e-14)))
  # A pdBlocked() by element: here the intercept is the sum of the indicators.
  blocked <- function(v) {
    nlme::pdBlocked(list(
      nlme::pdSymm(diag(c(1, 0.25e-6)), ~income, c("(Intercept)", "income")),
      nlme::pdIdent(diag(v, 3L), ~ f - 1, c("fa", "fb", "fc"))
    ))
  }
  expect_false(singular(blocked(0.5)))
  expect_true(singular(blocked(1e-7)))
  # One variance for the columns of a spline, the last of them near 0.
  d$knots <- outer(d$income, 1000 * 1:5, function(x, k) pmax(x - k, 0)^3)
  spline <- function(v) {
    v <- v / max(colMeans(d$knots^2))
    nlme::pdIdent(diag(v, 5L), ~ knots - 1, paste0("knots", 1:5))
  }
  expect_false(singular(spline(1)))
  expect_true(singular(spline(1e-7)))
})

# ---- autoscale ---------------------------------------------------------------

test_that("a fit under `autoscale = TRUE` is read in the units of the data", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("broom")
  skip_if_not_installed("marginaleffects")
  skip_if_not("autoscale" %in% names(formals(lme4::glmerControl)))
  d <- vu_data()
  far <- vu_in(d, 1000)
  # The AME look the data of a fit up from its formula.
  logit <- function(f, d, ...) {
    environment(f) <- environment()
    control <- lme4::glmerControl(...)
    lme4::glmer(f, data = d, family = stats::binomial(), control = control)
  }
  linear <- function(f, d, ...) {
    environment(f) <- environment()
    lmerTest::lmer(f, data = d, control = lme4::lmerControl(...))
  }
  expect_same <- function(model, f, ...) {
    one <- vu_rows(model(f, vu_in(d, 1)), 1, ...)
    at <- vu_rows(model(f, far, autoscale = TRUE), 1000, ...)
    expect_identical(at$row, one$row)
    expect_lt(max(abs(at$b - one$b) / one$se), 0.01)
    expect_lt(max(abs(at$se / one$se - 1)), 5e-3)
    expect_lt(max(abs(at$p - one$p), na.rm = TRUE), 5e-3)
  }
  # The marginal AME took coefficients of scaled predictors for those of the
  # data. With a single predictor, so does fixef() of lme4.
  expect_same(logit, bin ~ income + x2 + (1 | id), show_columns = VU_AME)
  expect_same(logit, bin ~ income + (1 | id))
  expect_same(linear, score ~ income + x2 + (1 | id), show_columns = VU_AME)
  # The Satterthwaite df and the REML criterion.
  near <- linear(score ~ income + (1 | id), vu_in(d, 1))
  own <- .merMod_in_data_units(
    linear(score ~ income + (1 | id), far, autoscale = TRUE)
  )
  df <- function(fit) stats::coef(summary(fit))[, "df"]
  expect_lt(max(abs(df(own) / df(near) - 1)), 1e-3)
  gap <- as.numeric(stats::logLik(near) - stats::logLik(own))
  expect_lt(abs(gap - log(1000)), 1e-3)
  # The test of a random intercept, against the fit without it, by REML.
  lrt <- function(d, ...) {
    d$item <- factor(rep(1:8, each = nrow(d) / 8L))
    d$score <- d$score + 0.3 * (as.integer(d$item) %% 3L - 1)
    fit <- linear(score ~ income + x2 + (1 | id) + (1 | item), d, ...)
    td <- as.data.frame(broom::tidy(table_regression(fit, re_test = "lrt")))
    td$statistic[td$term == "re::id::(Intercept)"]
  }
  one <- lrt(vu_in(d, 1))
  expect_gt(one, 1)
  expect_lt(abs(lrt(far, autoscale = TRUE) / one - 1), 1e-3)
  # Centered predictors and no intercept: another model.
  expect_error(
    table_regression(logit(bin ~ 0 + income + (1 | id), far, autoscale = TRUE)),
    "no intercept and centered predictors",
    class = "spicy_unsupported"
  )
})

# ---- The score ---------------------------------------------------------------

# The score of a fit that stopped after a few steps is the gradient, at its
# estimates `b`, of the log-likelihood written by hand. Gaps in standard errors.
expect_score <- function(fit, loglik, b, score = .fit_score(fit)) {
  expect_gt(.distance_left(fit), 0.1)
  se <- sqrt(diag(.fit_vcov(fit)))
  gap <- (score - numDeriv::grad(loglik, unname(b)))[seq_along(se)] * se
  expect_lt(max(abs(gap)), 1e-4)
}

test_that("polr: the score of the likelihood by hand, five links", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("numDeriv")
  d <- vu_in(vu_data(), 1)
  X <- cbind(d$income, d$x2)
  k <- as.integer(d$ord)
  links <- list(
    logistic = stats::plogis,
    probit = stats::pnorm,
    loglog = function(q) exp(-exp(-q)),
    cloglog = function(q) -expm1(-exp(q)),
    cauchit = stats::pcauchy
  )
  for (link in names(links)) {
    fit <- MASS::polr(
      ord ~ income + x2 + offset(off),
      data = d,
      weights = w,
      method = link,
      control = list(maxit = 3)
    )
    loglik <- function(b) {
      below <- function(k) {
        u <- c(-Inf, b[3:5], Inf)[k] - drop(X %*% b[1:2]) - d$off
        links[[link]](pmin(pmax(u, -100), 100))
      }
      sum(d$w * log(below(k + 1L) - below(k)))
    }
    expect_score(fit, loglik, c(fit$coefficients, fit$zeta))
  }
})

test_that("a censored multinom: the information of its likelihood", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("numDeriv")
  d <- vu_in(vu_data(), 1)
  shares <- function(f) unname(stats::model.matrix(~ 0 + factor(f)))
  # The candidate categories of a row: its own and, for two rows in three,
  # another. The Hessian of nnet takes each row for a complete one.
  d$among <- pmax(shares(d$nom), shares(d$f))
  expect_setequal(rowSums(d$among), 1:2)
  X <- stats::model.matrix(~ income + x2, d)
  loglik <- function(b) {
    P <- exp(cbind(0, X %*% matrix(b, ncol(X))))
    sum(d$w * log(rowSums(d$among * P) / rowSums(P)))
  }
  for (hess in c(FALSE, TRUE)) {
    fit <- nnet::multinom(
      among ~ income + x2,
      d,
      weights = w,
      censored = TRUE,
      Hess = hess,
      trace = FALSE
    )
    H <- -numDeriv::hessian(loglik, as.vector(t(stats::coef(fit))))
    expect_equal(unname(.fit_vcov(fit)), solve(H), tolerance = 1e-5)
    expect_lt(max(diag(stats::vcov(fit)) / diag(.fit_vcov(fit))), 0.9)
  }
  # Two candidates are not two observations: no remedy by one row for each.
  err <- expect_error(
    table_regression(fit, vcov = "HC0"),
    "matrix of candidate categories",
    class = "spicy_unsupported_vcov"
  )
  expect_no_match(conditionMessage(err), "Refit", fixed = TRUE)
  # Its design is rebuilt on the data, even with the Hessian of nnet at hand.
  d <- d[rev(seq_len(nrow(d))), ]
  expect_error(table_regression(fit), class = "spicy_invalid_input")
})

test_that("multinom: the score of the likelihood by hand", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("numDeriv")
  d <- vu_in(vu_data(), 1)
  shares <- function(f) unname(stats::model.matrix(~ 0 + factor(f)))
  Y <- shares(d$nom)
  d$counts <- 2 * Y + shares(d$f)
  # The candidate categories of a censored row: its own and another.
  d$among <- pmax(Y, shares(d$f))
  d$offs <- cbind(0, d$off, -d$off)
  plain <- stats::model.matrix(~ income + x2, d)
  # nnet maximizes the likelihood less the decay times the squared coefficients.
  by_hand <- function(fit, Y, X = plain, w = 1, off = 0, decay = 0) {
    loglik <- function(b) {
      eta <- cbind(0, X %*% matrix(b, ncol(X))) + off
      P <- exp(eta) / rowSums(exp(eta))
      row <- if (fit$censored) log(rowSums(Y * P)) else rowSums(Y * log(P))
      sum(w * row) - sum(decay * b^2)
    }
    expect_score(fit, loglik, as.vector(t(stats::coef(fit))))
  }
  f <- nom ~ income + x2
  by_hand(
    nnet::multinom(f, d, weights = w, maxit = 3, trace = FALSE),
    Y,
    w = d$w
  )
  by_hand(
    nnet::multinom(update(f, ~ . + offset(offs)), d, maxit = 3, trace = FALSE),
    Y,
    off = d$offs
  )
  by_hand(
    nnet::multinom(update(f, bin ~ .), d, maxit = 3, trace = FALSE),
    shares(d$bin)
  )
  by_hand(
    nnet::multinom(update(f, counts ~ .), d, maxit = 3, trace = FALSE),
    d$counts
  )
  by_hand(
    nnet::multinom(
      update(f, among ~ .),
      d,
      censored = TRUE,
      maxit = 3,
      trace = FALSE
    ),
    d$among
  )
  by_hand(
    nnet::multinom(f, d, decay = 0.5, maxit = 3, trace = FALSE),
    Y,
    decay = 0.5
  )
  # The contrasts of the fit, not those of the session.
  by_hand(
    nnet::multinom(
      nom ~ income + f,
      d,
      contrasts = list(f = "contr.sum"),
      Hess = TRUE,
      maxit = 3,
      trace = FALSE
    ),
    Y,
    X = stats::model.matrix(~ income + f, d, list(f = "contr.sum"))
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
  local_mocked_bindings(.polr_derivatives = function(fit) {
    nm <- c(names(fit$coefficients), names(fit$zeta))
    H <- matrix(1, length(nm), length(nm), dimnames = list(nm, nm))
    list(score = 0 * diag(H), information = H)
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
