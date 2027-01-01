# The AME of a sample-selection fit (sampleSelection::selection() and
# heckit()): the selection equation on the probability of being observed,
# the outcome equation on the expected outcome in the whole population.
#
# The oracles are the closed forms, the predictions of sampleSelection, the
# probit and linear twins of a fit whose correlation is held at 0, and the
# hand oracle of helper-ame-oracle.R, which takes the block of the covariance
# of one equation alone.

skip_if_no_sa <- function() {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("numDeriv")
}

# Mroz87 with a factor in each equation and the family income in thousands:
# in dollars, maxLik() finds the information matrix of some fits singular.
# With `gaps`, a regressor of the outcome is unknown on 20 rows not selected,
# which stay in the fit and out of the average of the outcome equation, and
# `age` on one row, which leaves the fit.
sa_data <- function(gaps = FALSE) {
  e <- new.env()
  utils::data("Mroz87", package = "sampleSelection", envir = e)
  d <- e$Mroz87
  d$faminc <- d$faminc / 1000
  d$kids <- factor(ifelse(d$kids5 + d$kids618 > 0, "yes", "no"))
  d$city <- factor(d$city, labels = c("no", "yes"))
  d$w <- rep(c(1, 2, 1, 3), length.out = nrow(d))
  d$high <- ifelse(d$lfp == 1, d$wage > 4, NA)
  if (gaps) {
    d$exper[which(d$lfp == 0)[1:20]] <- NA
    d$age[5] <- NA
  }
  d
}

# The equations, in the frame of the test: a fit reads its data, `start`,
# `weights` and `subset` again where its formulas were written.
sa_formulas <- function(env = parent.frame()) {
  evalq(
    {
      sa_s <- lfp ~ age + faminc + kids + educ
      sa_o <- wage ~ exper + educ + city
      sa_o2 <- wage ~ exper * educ + I(exper^2) + city
    },
    env
  )
}

# The hand oracle of both equations. `d`: the rows of the fit.
sa_oracle <- function(fit, d, fs, fo, w = NULL) {
  one <- function(eq, f, linkinv, d, w) {
    rhs <- stats::delete.response(stats::terms(f))
    prep <- ame_prep_rhs(rhs, d)
    at <- fit$param$index[[eq]]
    nm <- colnames(prep(d)$X)
    V <- unname(stats::vcov(fit))[at, at]
    dimnames(V) <- list(nm, nm)
    b <- stats::setNames(unname(stats::coef(fit))[at], nm)
    ame_oracle(prep, ame_pf_link(linkinv), b, V, d, all.vars(rhs), w)
  }
  s <- one("betaS", fs, stats::pnorm, d, w)
  known <- stats::complete.cases(d[all.vars(fo)[-1L]])
  binary <- identical(fit$outcomeVar, "binary")
  o <- one(
    "betaO",
    fo,
    if (binary) stats::pnorm else identity,
    d[known, ],
    w[known]
  )
  s$key <- sub("NA$", "selection", s$key)
  o$key <- sub("NA$", "outcome", o$key)
  rbind(s, o)
}

sa_long <- function(fit, eq = NULL, ...) {
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "se", "ame", "ame_se"),
    output = "long",
    ...
  ))
  lo <- lo[!(lo$is_reference %in% TRUE), ]
  if (is.null(eq)) lo else lo[lo$outcome_level %in% eq, ]
}
sa_row <- function(lo, term, type) {
  r <- lo[lo$term == term & lo$estimate_type == type, ]
  expect_identical(nrow(r), 1L, label = paste(term, type))
  r
}

# The starting values of a fit by maximum likelihood, from the two steps,
# whose correlation may be beyond 1.
sa_start <- function(two) {
  b <- stats::coef(two)
  b <- b[names(b) != "invMillsRatio"]
  b[["rho"]] <- max(-0.9, min(0.9, b[["rho"]]))
  b
}

# The AME rows of the table, with the default Jacobian of marginaleffects.
sa_ame <- function(fit, ...) {
  lo <- sa_long(fit, ...)
  a <- lo[lo$estimate_type == "ame" & !is.na(lo$estimate), ]
  a[c("term", "estimate", "std.error", "df")]
}

# The hand oracle under the terms of the table, and these rows met by it: the
# standard errors to the error of that one-sided Jacobian.
sa_want <- function(...) {
  want <- sa_oracle(...)
  want$term <- sub("(.*)\\|(.*)", "\\2: \\1", want$key)
  want
}
expect_sa_ame <- function(fit, ...) {
  got <- sa_ame(fit)
  want <- sa_want(fit, ...)
  expect_setequal(got$term, want$term)
  i <- match(want$term, got$term)
  expect_equal(got$estimate[i], want$est, tolerance = 1e-6)
  expect_equal(got$std.error[i], want$se, tolerance = 5e-3)
}

# The change of the prediction of the equation `eq` when `v` rises by `step`,
# averaged over the rows `d`, with its delta-method standard error.
sa_move <- function(fit, eq, f, d, v, step, link = stats::pnorm, w = NULL) {
  rhs <- stats::delete.response(stats::terms(f))
  X0 <- stats::model.matrix(rhs, d)
  d[[v]] <- d[[v]] + step
  X1 <- stats::model.matrix(rhs, d)
  change <- function(b) {
    stats::weighted.mean(
      link(drop(X1 %*% b)) - link(drop(X0 %*% b)),
      w %||% rep(1, nrow(d))
    )
  }
  at <- fit$param$index[[c(selection = "betaS", outcome = "betaO")[[eq]]]]
  b <- unname(stats::coef(fit))[at]
  J <- numDeriv::jacobian(change, b)
  V <- unname(stats::vcov(fit))[at, at]
  list(est = change(b), se = sqrt(drop(J %*% V %*% t(J))))
}

# The warnings of an expression, and its value.
sa_said <- function(expr) {
  said <- character()
  value <- withCallingHandlers(expr, warning = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  list(value = value, said = said)
}

# Simulated data with a binary outcome, a factor that enters an interaction
# and weights that are no whole numbers.
sa_binary <- function(n = 600) {
  withr::local_seed(11)
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::rnorm(n),
    b = factor(ifelse(stats::runif(n) > 0.5, "yes", "no")),
    w = round(stats::runif(n, 0.5, 2), 2)
  )
  u <- stats::rnorm(n)
  v <- 0.4 * u + sqrt(1 - 0.4^2) * stats::rnorm(n)
  d$s <- 0.5 + 0.8 * d$z + 0.3 * d$x + u > 0
  b <- d$b == "yes"
  d$y <- -0.2 + 0.6 * d$x + 0.5 * b + 0.3 * d$x * b + v > 0
  d$y[!d$s] <- NA
  d
}

sa_text <- function(...) {
  x <- paste(capture.output(print(table_regression(...))), collapse = " ")
  gsub("[\\s\u00a0\u202f]+", " ", x, perl = TRUE)
}

# ---- Maximum likelihood -----------------------------------------------------

test_that("the AME of a fit by maximum likelihood meet the oracle", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data(gaps = TRUE)
  fs <- lfp ~ age + I(age^2) + faminc + kids + educ
  fit <- sampleSelection::selection(fs, sa_o2, d)
  used <- d[!is.na(d$age), ]
  expect_identical(nrow(used), as.integer(fit$param$nObs))
  expect_ame_matches(ame_spicy(fit), sa_oracle(fit, used, fs, sa_o2))
})

test_that("the AME are the derivatives of the predictions of the fit", {
  skip_if_no_sa()
  d <- sa_data()
  # predict() evaluates the formulas of the call again, in its own frame.
  fit <- sampleSelection::selection(
    lfp ~ age + faminc + kids + educ,
    wage ~ exper * educ + I(exper^2) + city,
    d
  )
  slope <- function(v, ...) {
    h <- 1e-4 * diff(range(d[[v]]))
    at <- function(x) {
      nd <- d
      nd[[v]] <- x
      mean(stats::predict(fit, newdata = nd, ...))
    }
    (at(d[[v]] + h) - at(d[[v]] - h)) / (2 * h)
  }
  lo <- sa_long(fit)
  expect_equal(
    sa_row(lo, "outcome: educ", "ame")$estimate,
    slope("educ", type = "unconditional"),
    tolerance = 1e-7
  )
  expect_equal(
    sa_row(lo, "selection: educ", "ame")$estimate,
    slope("educ", part = "selection", type = "response"),
    tolerance = 1e-6
  )
})

test_that("without correlation, each equation is its probit or linear twin", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  probit <- stats::glm(sa_s, stats::binomial("probit"), d, epsilon = 1e-14)
  ols <- stats::lm(sa_o, d, subset = lfp == 1)
  # rho held at 0: the likelihood splits into those of the two twins, and
  # sigma is the maximum-likelihood one.
  fit <- sampleSelection::selection(
    sa_s,
    sa_o,
    d,
    start = c(
      stats::coef(probit),
      stats::coef(ols),
      sigma = sqrt(mean(stats::residuals(ols)^2)),
      rho = 0
    ),
    fixed = "rho"
  )
  # The fit has the observed information, glm() the expected one.
  X <- stats::model.matrix(probit)
  eta <- probit$linear.predictors
  q <- 2 * d$lfp - 1
  m <- q * stats::dnorm(eta) / stats::pnorm(q * eta)
  V <- solve(crossprod(X, m * (m + eta) * X), tol = 0)
  dimnames(V) <- list(colnames(X), colnames(X))
  twin <- as.data.frame(marginaleffects::avg_slopes(probit, vcov = V))
  lo <- sa_long(fit)
  for (v in c("age", "faminc", "educ", "kids")) {
    r <- sa_row(lo, paste0("selection: ", v, if (v == "kids") "yes"), "ame")
    t <- twin[twin$term == v, ]
    expect_equal(r$estimate, t$estimate, tolerance = 1e-5, label = v)
    expect_equal(r$std.error, t$std.error, tolerance = 1e-3, label = v)
  }
  s_ml <- sqrt(stats::df.residual(ols) / stats::nobs(ols))
  for (v in c("exper", "educ", "cityyes")) {
    r <- sa_row(lo, paste0("outcome: ", v), "ame")
    expect_equal(r$estimate, stats::coef(ols)[[v]], tolerance = 1e-6)
    expect_equal(
      r$std.error,
      sqrt(diag(stats::vcov(ols)))[[v]] * s_ml,
      tolerance = 1e-3
    )
  }
})

test_that("a binary outcome has its AME on its probability", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  fo <- high ~ educ + city + exper
  fit <- sampleSelection::selection(sa_s, fo, d)
  expect_identical(fit$outcomeVar, "binary")
  expect_ame_matches(ame_spicy(fit), sa_oracle(fit, d, sa_s, fo))
  b <- stats::coef(fit)[fit$param$index$betaO]
  eta <- drop(stats::model.matrix(~ educ + city + exper, d) %*% b)
  expect_equal(
    sa_row(sa_long(fit), "outcome: educ", "ame")$estimate,
    mean(stats::dnorm(eta)) * b[["educ"]],
    tolerance = 1e-6
  )
})

test_that("weights, a subset and starting values give the rows of the fit", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data(gaps = TRUE)
  used <- d[!is.na(d$age), ]
  weighted <- sampleSelection::selection(sa_s, sa_o, d, weights = d$w)
  expect_ame_matches(
    ame_spicy(weighted),
    sa_oracle(weighted, used, sa_s, sa_o, used$w)
  )
  # A fit given `start` has no two-step start, whose frame holds the data:
  # its rows are checked on those of its likelihood.
  started <- sampleSelection::selection(
    sa_s,
    sa_o,
    d,
    weights = d$w,
    start = stats::coef(weighted)
  )
  expect_sa_ame(started, used, sa_s, sa_o, used$w)
  part <- sampleSelection::selection(sa_s, sa_o, d, subset = age > 35)
  older <- used[used$age > 35, ]
  expect_identical(nrow(older), as.integer(part$param$nObs))
  expect_sa_ame(part, older, sa_s, sa_o)
  rows <- which(d$age > 35)
  by_row <- sampleSelection::selection(sa_s, sa_o, d, subset = rows)
  expect_sa_ame(by_row, older, sa_s, sa_o)
})

test_that("a binary outcome keeps its AME with weights, rows left out and an interaction", {
  skip_if_no_sa()
  d <- sa_binary()
  fs <- s ~ z + x
  fo <- y ~ x * b
  fit <- sampleSelection::selection(fs, fo, d, weights = d$w)
  expect_true(all(is.finite(diag(stats::vcov(fit)))))
  expect_ame_matches(ame_spicy(fit), sa_oracle(fit, d, fs, fo, d$w))
  # The weights of a fit with a `subset` are those of its rows.
  part <- d[d$x > -1, ]
  sub <- sampleSelection::selection(
    fs,
    fo,
    d,
    weights = part$w,
    subset = x > -1,
    start = stats::coef(fit)
  )
  expect_identical(nrow(part), as.integer(sub$param$nObs))
  expect_sa_ame(sub, part, fs, fo, part$w)
  # Another weight on one selected row.
  part$w[which(part$s)[3L]] <- 5
  expect_warning(sa_long(sub), "no longer those", class = "spicy_fallback")
})

test_that("rows of weight 0 are out of the average", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  d$w0 <- rep(0:2, length.out = nrow(d))
  kept <- d[d$w0 > 0, ]
  fit <- sampleSelection::selection(sa_s, sa_o, d, weights = d$w0)
  expect_ame_matches(ame_spicy(fit), sa_oracle(fit, kept, sa_s, sa_o, kept$w0))
})

# ---- Two steps --------------------------------------------------------------

test_that("the AME of a two-step fit meet the oracle, in both equations", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data(gaps = TRUE)
  used <- d[!is.na(d$age), ]
  fit <- sampleSelection::heckit(sa_s, sa_o2, d)
  sp <- ame_spicy(fit)
  expect_ame_matches(sp, sa_oracle(fit, used, sa_s, sa_o2))
  # The error terms have none.
  expect_false(any(grepl("Mills|sigma|rho", sp$key)))
  # Weighted.
  wfit <- sampleSelection::heckit(sa_s, sa_o, d, weights = d$w)
  expect_ame_matches(
    ame_spicy(wfit),
    sa_oracle(wfit, used, sa_s, sa_o, used$w)
  )
})

test_that("the first step is the probit twin, the second gives its own rows", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  fit <- sampleSelection::heckit(sa_s, sa_o, d)
  probit <- stats::glm(sa_s, stats::binomial("probit"), d, epsilon = 1e-14)
  V <- unname(stats::vcov(fit))[1:5, 1:5]
  dimnames(V) <- dimnames(stats::vcov(probit))
  # The one-sided Jacobian misses the standard error of `age` by about 1e-3.
  withr::local_options(
    marginaleffects_numDeriv = list(method = "Richardson")
  )
  twin <- as.data.frame(marginaleffects::avg_slopes(probit, vcov = V))
  lo <- sa_long(fit)
  for (v in c("age", "faminc", "educ", "kids")) {
    r <- sa_row(lo, paste0("selection: ", v, if (v == "kids") "yes"), "ame")
    t <- twin[twin$term == v, ]
    expect_equal(r$estimate, t$estimate, tolerance = 1e-5, label = v)
    expect_equal(r$std.error, t$std.error, tolerance = 1e-3, label = v)
  }
  # A term linear in the outcome equation: the coefficient and its standard
  # error, Heckman's corrected one.
  for (v in paste0("outcome: ", c("exper", "educ", "cityyes"))) {
    a <- sa_row(lo, v, "ame")
    b <- sa_row(lo, v, "B")
    expect_equal(a$estimate, b$estimate, tolerance = 1e-8, label = v)
    expect_equal(a$std.error, b$std.error, tolerance = 1e-3, label = v)
  }
})

# ---- The data ---------------------------------------------------------------

test_that("the data are those of the fit, whatever they became since", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  ml <- sampleSelection::selection(sa_s, sa_o, d)
  two <- sampleSelection::heckit(sa_s, sa_o, d)
  before <- list(sa_ame(ml), sa_ame(two))
  d$educ <- 2 * d$educ
  d <- d[nrow(d):1, ]
  expect_equal(sa_ame(ml), before[[1L]])
  expect_equal(sa_ame(two), before[[2L]])
  # Gone: the factors keep their levels, and their AME.
  rm(d)
  expect_equal(sa_ame(ml), before[[1L]])
  expect_equal(sa_ame(two), before[[2L]])
})

test_that("a fit without the frame of its data is checked or left empty", {
  skip_if_no_sa()
  sa_formulas()
  own <- sa_data()
  d <- own
  start <- stats::coef(sampleSelection::selection(sa_s, sa_o, d))
  fit <- sampleSelection::selection(sa_s, sa_o, d, start = start)
  expect_sa_ame(fit, own, sa_s, sa_o)
  empty <- function(why) {
    expect_warning(lo <- sa_long(fit), why, class = "spicy_fallback")
    expect_false(any(lo$estimate_type == "ame"))
  }
  changed <- "no longer those it was fitted on"
  # Another scale, another order, other rows.
  d$educ <- 2 * own$educ
  empty(changed)
  d <- own[nrow(own):1, ]
  empty(changed)
  d <- own[1:700, ]
  empty(changed)
  rm(d)
  empty("no longer found")
})

test_that("a change on one selected row is seen in a fit given `start`", {
  skip_if_no_sa()
  sa_formulas()
  own <- sa_data()
  d <- own
  w <- own$w
  start <- stats::coef(sampleSelection::selection(sa_s, sa_o, d, weights = w))
  fit <- sampleSelection::selection(sa_s, sa_o, d, weights = w, start = start)
  expect_type(.selection_ame_rows(fit), "list")
  row <- which(own$lfp == 1)[7L]
  changed <- "the data of the fit are no longer those it was fitted on."
  w[row] <- 2 * w[row]
  expect_identical(.selection_ame_rows(fit), changed)
  w <- own$w
  for (v in c("wage", "exper")) {
    d[[v]][row] <- d[[v]][row] + 1
    expect_identical(.selection_ame_rows(fit), changed, label = v)
    d <- own
  }
  # The likelihood of the fit alone holds its rows.
  fit$objectiveFn <- NULL
  expect_warning(
    sa_long(fit),
    "it does not keep its rows, and its data cannot be checked",
    class = "spicy_fallback"
  )
})

test_that("a regressor alone, rescaled since the fit, is seen", {
  skip_if_no_sa()
  own <- sa_data()
  d <- own
  # Without intercept, the design is that regressor.
  fit <- sampleSelection::selection(
    lfp ~ educ - 1,
    wage ~ exper + educ,
    d,
    start = c(0.03, 0, 0, 0.5, 4, 0.1)
  )
  expect_type(.selection_ame_rows(fit), "list")
  d$educ <- 2 * own$educ
  expect_match(.selection_ame_rows(fit), "no longer those")
})

test_that("an outcome equation without a regressor has no AME", {
  skip_if_no_sa()
  d <- sa_data()
  fit <- sampleSelection::selection(lfp ~ age + educ, wage ~ 1, d)
  again <- sampleSelection::selection(
    lfp ~ age + educ,
    wage ~ 1,
    d,
    start = stats::coef(fit)
  )
  for (f in list(fit, again)) {
    expect_setequal(sa_ame(f)$term, c("selection: age", "selection: educ"))
  }
})

test_that("a fit made without `data` has its AME", {
  skip_if_no_sa()
  d <- sa_data()
  # The default of `data` finds the variables of the workspace alone.
  vars <- c("lfp", "age", "educ", "wage", "exper")
  list2env(d[vars], globalenv())
  withr::defer(rm(list = vars, envir = globalenv()))
  fit <- sampleSelection::selection(lfp ~ age + educ, wage ~ exper)
  twin <- sampleSelection::selection(lfp ~ age + educ, wage ~ exper, d)
  want <- sa_ame(twin)
  expect_equal(sa_ame(fit), want, tolerance = 1e-8)
  # The same, given its starting values.
  start <- stats::coef(twin)
  started <- sampleSelection::selection(
    lfp ~ age + educ,
    wage ~ exper,
    start = start
  )
  got <- sa_ame(started)
  expect_equal(got$term, want$term)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-4)
  expect_equal(got$std.error, want$std.error, tolerance = 5e-3)
})

test_that("a list or an environment given as `data` has its AME", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data(gaps = TRUE)
  used <- d[!is.na(d$age), ]
  part <- used[used$educ > 9, ]
  start <- sa_start(sampleSelection::heckit(sa_s, sa_o, d))
  # Found there, before the variables around the formulas.
  age <- rev(d$age)
  for (e in list(as.list(d), list2env(d))) {
    two <- sampleSelection::heckit(sa_s, sa_o, e)
    expect_sa_ame(two, used, sa_s, sa_o)
    # Read again in `data`, its `subset` too.
    fit <- sampleSelection::selection(
      sa_s,
      sa_o,
      e,
      subset = educ > 9,
      start = start
    )
    expect_identical(as.integer(fit$param$nObs), nrow(part))
    expect_sa_ame(fit, part, sa_s, sa_o)
  }
  # An environment holds the variables of today.
  e$educ <- 2 * e$educ
  expect_warning(sa_long(two), "no longer those", class = "spicy_fallback")
})

test_that("a predictor kept outside `data` has its AME", {
  skip_if_no_sa()
  d <- sa_data(gaps = TRUE)
  years <- d$age / 10
  used <- cbind(d, years)[!is.na(d$age), ]
  fs <- lfp ~ years + faminc
  fo <- wage ~ exper + years
  two <- sampleSelection::heckit(fs, fo, d)
  expect_sa_ame(two, used, fs, fo)
  start <- sa_start(two)
  fit <- sampleSelection::selection(fs, fo, d, start = start, subset = educ > 9)
  expect_sa_ame(fit, used[used$educ > 9, ], fs, fo)
})

test_that("a term that reads the other rows is held at what the fit read", {
  skip_if_no_sa()
  d <- sa_data(gaps = TRUE)
  d$centered <- d$educ - mean(d$educ)
  fit <- sampleSelection::selection(
    lfp ~ poly(kids618, 2) + educ,
    wage ~ I((educ - mean(educ))^2) + exper,
    d
  )
  twin <- sampleSelection::selection(
    lfp ~ poly(kids618, 2) + educ,
    wage ~ I(centered^2) + exper,
    d
  )
  a <- sa_long(fit)
  b <- sa_long(twin)
  expect_equal(
    a$estimate[a$estimate_type == "ame"],
    b$estimate[b$estimate_type == "ame"],
    tolerance = 1e-6
  )
})

test_that("a term that reads the other rows reads those a `subset` leaves out", {
  skip_if_no_sa()
  d <- sa_data()
  d$inside <- (d$educ - mean(d$educ))^2
  fit <- sampleSelection::selection(
    lfp ~ age + I((educ - mean(educ))^2),
    wage ~ exper + scale(educ),
    d,
    subset = age > 35
  )
  twin <- sampleSelection::selection(
    lfp ~ age + inside,
    wage ~ exper + scale(educ),
    d,
    subset = age > 35
  )
  expect_equal(stats::coef(fit), stats::coef(twin), ignore_attr = TRUE)
  a <- sa_ame(fit)
  b <- sa_ame(twin)
  at <- c("selection: age", "outcome: exper", "outcome: scale(educ)")
  expect_equal(
    a[match(at, a$term), ],
    b[match(at, b$term), ],
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  # The slope of the squared distance to the mean of every row.
  used <- d[d$age > 35, ]
  g <- stats::coef(fit)[1:3]
  z <- drop(cbind(1, used$age, used$inside) %*% g)
  expect_equal(
    a$estimate[a$term == "selection: I((educ - mean(educ))^2)"],
    mean(stats::dnorm(z) * g[[3L]] * 2 * (used$educ - mean(d$educ))),
    tolerance = 1e-5
  )
})

test_that("a selected row with an infinite outcome is out, as in the fit", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  # A wage of 0 has no logarithm: selection() leaves its row out, and
  # heckit(), which gives the starting values, does not.
  zero <- which(d$lfp == 1)[1:4]
  d$wage[zero] <- 0
  fo <- log(wage) ~ exper + educ
  clean <- sampleSelection::selection(sa_s, fo, d[-zero, ])
  fit <- sampleSelection::selection(sa_s, fo, d, start = stats::coef(clean))
  expect_identical(as.integer(fit$param$nObs), nrow(d) - 4L)
  expect_sa_ame(fit, d[-zero, ], sa_s, fo)
})

# The standard error of the AME of `v` in a probit, `v` held by `fixed`: the
# delta method on the covariance of the estimated coefficients alone.
sa_held_se <- function(fit, eq, X, v) {
  at <- fit$param$index[[eq]]
  b <- stats::setNames(stats::coef(fit)[at], colnames(X))
  free <- !unname(fit$fixed[at])
  z <- drop(X %*% b)
  J <- b[[v]] * colMeans(-z * stats::dnorm(z) * X)[free]
  V <- unname(stats::vcov(fit))[at, at][free, free]
  sqrt(drop(J %*% V %*% J))
}

test_that("a coefficient held by `fixed` counts for no variance in the AME", {
  skip_if_no_sa()
  d <- sa_data()
  d$ages <- cut(d$age, c(0, 38, 48, 100), labels = c("young", "mid", "old"))
  fs <- lfp ~ age + faminc + kids + educ
  fo <- wage ~ exper + I(exper^2) + educ + ages
  free <- sampleSelection::selection(fs, fo, d)
  start <- stats::coef(free)
  at <- c(free$param$index$betaS[2L], free$param$index$betaO[c(3L, 4L, 6L)])
  fit <- sampleSelection::selection(fs, fo, d, start = start, fixed = at)
  # The standard error of `age` is small: the one-sided Jacobian misses 1%.
  withr::local_options(
    marginaleffects_numDeriv = list(method = "Richardson")
  )
  lo <- sa_long(fit)
  # What `fixed` holds is not estimated: no standard error, no test.
  held <- c(
    "selection: age",
    "outcome: I(exper^2)",
    "outcome: educ",
    "outcome: agesold"
  )
  for (k in seq_along(held)) {
    b <- sa_row(lo, held[k], "B")
    expect_equal(b$estimate, start[[at[k]]], label = held[k])
    expect_true(all(is.na(b[c("std.error", "p.value", "df")])), label = held[k])
  }
  want <- sa_want(fit, d, fs, fo)
  got <- lo[lo$estimate_type == "ame", ]
  got <- got[match(want$term, got$term), ]
  expect_equal(got$estimate, want$est, tolerance = 1e-6)
  # In a linear equation, the AME of a predictor held whole, or of a level
  # held, is the constant held. That of a predictor with a free term, or of
  # another level, is estimated.
  constant <- want$term %in% held[3:4]
  expect_identical(sum(constant), 2L)
  expect_true(all(c("outcome: exper", "outcome: agesmid") %in% want$term))
  expect_true(all(is.na(got[constant, c("std.error", "p.value", "df")])))
  expect_equal(got$std.error[!constant], want$se[!constant], tolerance = 1e-3)
  expect_false(anyNA(got$p.value[!constant]))
  # In a probit, it depends on the other coefficients.
  expect_equal(
    sa_row(lo, "selection: age", "ame")$std.error,
    sa_held_se(fit, "betaS", stats::model.matrix(fs[-2L], d), "age"),
    tolerance = 1e-3
  )
  # `cut2` held in another coding. The contrasts with the first level of a sum
  # coding are -cut1 + cut2 and -2 * cut1 - cut2; those with the last level, in
  # that of SAS, are cut1, estimated, and cut2, a constant.
  d$cut <- factor(as.integer(d$ages))
  fs <- lfp ~ educ
  fo <- wage ~ cut
  at <- free$param$index$betaS[2L] + 3L
  weights <- list(
    contr.sum = c(cut2 = 1, cut3 = 2),
    contr.SAS = c(cut1 = 1, cut2 = NA)
  )
  for (coding in names(weights)) {
    withr::local_options(contrasts = c(coding, "contr.poly"))
    start <- sa_start(sampleSelection::heckit(fs, fo, d))
    expect_identical(names(start)[at], "cut2")
    fit <- sampleSelection::selection(fs, fo, d, start = start, fixed = at)
    a <- sa_ame(fit, "outcome")
    w <- weights[[coding]]
    a <- a[match(paste0("outcome: ", names(w)), a$term), ]
    se <- sqrt(stats::vcov(fit)[at - 1L, at - 1L])
    expect_equal(a$std.error, unname(w) * se, tolerance = 1e-3, label = coding)
    expect_identical(is.na(a$df), unname(is.na(w)), label = coding)
  }
})

test_that("the AME of a held coefficient is tested in both probits", {
  skip_if_no_sa()
  d <- sa_binary()
  fs <- s ~ z + x
  fo <- y ~ x + b
  free <- sampleSelection::selection(fs, fo, d)
  index <- free$param$index
  # A predictor of each equation held away from its estimate, and one held
  # out of the selection.
  at <- c(index$betaS[2L], index$betaO[2L], index$betaS[3L])
  start <- stats::coef(free)
  start[at] <- c(0.7, 0.5, 0)
  fit <- sampleSelection::selection(fs, fo, d, start = start, fixed = at)
  expect_identical(fit$outcomeVar, "binary")
  # A variance of 0 for what is held, not a missing one.
  expect_true(all(stats::vcov(fit)[at, ] == 0))
  lo <- sa_long(fit)
  for (k in 1:2) {
    term <- c("selection: z", "outcome: x")[k]
    X <- stats::model.matrix(list(fs, fo)[[k]][-2L], d)
    b <- stats::coef(fit)[index[[c("betaS", "betaO")[k]]]]
    v <- colnames(X)[2L]
    a <- sa_row(lo, term, "ame")
    expect_equal(
      a$estimate,
      mean(stats::dnorm(drop(X %*% b))) * c(0.7, 0.5)[k],
      tolerance = 1e-6,
      label = term
    )
    se <- sa_held_se(fit, c("betaS", "betaO")[k], X, v)
    expect_equal(a$std.error, se, tolerance = 5e-3, label = term)
    expect_false(is.na(a$p.value), label = term)
    expect_true(is.na(sa_row(lo, term, "B")$std.error), label = term)
  }
  # Held at 0, the AME is 0 whatever the other coefficients.
  a <- sa_row(lo, "selection: x", "ame")
  expect_equal(a$estimate, 0)
  expect_true(all(is.na(a[c("std.error", "p.value", "df")])))
  # A probit held whole has nothing estimated: its AME are constants.
  whole <- sampleSelection::selection(
    fs,
    fo,
    d,
    start = stats::coef(free),
    fixed = index$betaS
  )
  lo <- sa_long(whole)
  a <- lo[lo$estimate_type == "ame", ]
  s <- a$outcome_level == "selection"
  expect_false(anyNA(a$estimate))
  expect_true(all(is.na(a$std.error[s]) & is.na(a$p.value[s])))
  expect_false(anyNA(a$std.error[!s]))
})

test_that("a factor keeps the coding it was fitted with", {
  skip_if_no_sa()
  d <- sa_data()
  d$ages <- cut(d$age, c(0, 38, 48, 100), labels = c("young", "mid", "old"))
  fs <- lfp ~ ages + faminc
  fo <- wage ~ exper + ages
  withr::with_options(list(contrasts = c("contr.sum", "contr.poly")), {
    two <- sampleSelection::heckit(fs, fo, d)
    ml <- sampleSelection::selection(fs, fo, d, start = sa_start(two))
    fits <- list(two, ml)
    then <- lapply(fits, sa_long)
  })
  expect_gt(sum(then[[1L]]$estimate_type == "ame"), 0L)
  # The names of the coefficients are the same under this other coding.
  codings <- list(getOption("contrasts"), c("contr.helmert", "contr.poly"))
  for (coding in codings) {
    withr::with_options(list(contrasts = coding), {
      expect_equal(lapply(fits, sa_long), then)
      expect_identical(getOption("contrasts"), coding)
    })
  }
})

test_that("an offset, which the fit leaves out, is left out of the AME", {
  skip_if_no_sa()
  d <- sa_data()
  k <- d$kids5
  without <- function(fun, ...) {
    fun(lfp ~ poly(age, 2) + faminc, wage ~ exper + educ, d, ...)
  }
  with_it <- function(fun, ...) {
    fun(
      lfp ~ offset(0.1 * k) + poly(age, 2) + faminc,
      wage ~ exper + offset(kids5) + educ,
      d,
      ...
    )
  }
  two <- without(sampleSelection::heckit)
  start <- sa_start(two)
  ml <- without(sampleSelection::selection, start = start)
  twins <- list(two, ml)
  fits <- list(
    with_it(sampleSelection::heckit),
    with_it(sampleSelection::selection, start = start)
  )
  for (i in 1:2) {
    # The day selection() counts it, the warning has to go.
    expect_equal(
      stats::coef(fits[[i]]),
      stats::coef(twins[[i]]),
      ignore_attr = TRUE
    )
    expect_warning(
      got <- sa_ame(fits[[i]]),
      "This `selection` fit did not apply its offset.",
      fixed = TRUE,
      class = "spicy_caveat"
    )
    expect_no_warning(want <- sa_ame(twins[[i]]))
    expect_equal(got, want, tolerance = 1e-8)
  }
  note <- sa_said(attr(table_regression(fits[[1L]]), "note"))
  expect_length(note$said, 1L)
  expect_no_match(note$value, "Offset", fixed = TRUE)
})

# ---- The table --------------------------------------------------------------

test_that("each AME stands in the group of its equation", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  fit <- sampleSelection::selection(sa_s, sa_o, d)
  df <- stats::df.residual(fit)
  lo <- sa_long(fit)
  a <- lo[lo$estimate_type == "ame", ]
  expect_setequal(
    a$term,
    c(
      paste0("selection: ", c("age", "faminc", "kidsyes", "educ")),
      paste0("outcome: ", c("exper", "educ", "cityyes"))
    )
  )
  expect_true(all(a$df == df))
  tab <- table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "data.frame"
  )
  # B and AME of the outcome equation, then of the selection equation.
  row <- function(x) {
    unname(unlist(utils::tail(as.list(x[trimws(x[[1L]]) == "educ", ]), 4L)))
  }
  expect_true(all(nzchar(row(tab))))
  # Beside a model of another class.
  ols <- stats::lm(sa_o, d, subset = lfp == 1)
  both <- table_regression(
    list(OLS = ols, Heckman = fit),
    show_columns = c("b", "ame"),
    output = "data.frame"
  )
  expect_identical(ncol(both), ncol(tab) + 2L)
  expect_equal(as.numeric(row(both)), as.numeric(row(tab)))
})

test_that("a contrast that bears the name of a level has its own row", {
  skip_if_no_sa()
  d <- sa_data()
  # The coefficients of `n`, n1 and n2, are not those of its levels 1 and 2.
  d$n <- factor(as.integer(cut(d$age, c(0, 38, 48, 100))) - 1L)
  fit <- function() sampleSelection::heckit(lfp ~ educ, wage ~ n, d)
  own <- function(x) unname(stats::coef(x)[x$param$index$betaO][2:3])
  # Under the default coding, the differences from the first level.
  ame <- own(fit())
  rows <- list(
    contr.helmert = c("n1", "n2", "0", "1", "2"),
    contr.sum = c("0", "1", "2")
  )
  says <- c(
    contr.helmert = "n: each coefficient is a contrast of the coding set on",
    contr.sum = "n: each coefficient compares its level with the mean of"
  )
  for (coding in names(rows)) {
    withr::local_options(contrasts = c(coding, "contr.poly"))
    two <- fit()
    tab <- table_regression(two, show_columns = c("b", "ame"))
    x <- as.data.frame(tab)
    x <- x[x$variable %in% "n", ][-1L, ]
    none <- rep(NA_real_, nrow(x) - 2L)
    expect_identical(x$level, rows[[coding]])
    expect_equal(x[["Outcome: B"]], c(own(two), none))
    expect_equal(x[["Outcome: AME"]], c(none, ame), tolerance = 1e-6)
    expect_match(attr(tab, "note"), says[[coding]], fixed = TRUE)
  }
})

test_that("a variance that is not finite leaves the estimates alone", {
  skip_if_no_sa()
  d <- sa_data()
  # With a predictor twice another, the information matrix is singular: the
  # variance is infinite in the first equation, not a number in the second.
  d$twice <- 2 * d$educ
  fs <- lfp ~ age + educ + twice
  fo <- wage ~ exper + educ
  two <- sampleSelection::heckit(fs, fo, d)
  ml <- sampleSelection::selection(fs, fo, d, start = sa_start(two))
  cols <- c("b", "se", "p", "df", "ame", "ame_se", "ame_p", "ame_df")
  for (fit in list(two, ml)) {
    V <- stats::vcov(fit)
    expect_false(any(is.finite(diag(V))[1:4]))
    got <- sa_said(sa_ame(fit))
    expect_length(got$said, 1L)
    expect_match(
      got$said,
      "(outcome: wage); SE, CI and p are left empty.",
      fixed = TRUE
    )
    a <- got$value
    expect_true(all(is.na(a$std.error)))
    b <- stats::coef(fit)[fit$param$index$betaS]
    z <- drop(stats::model.matrix(fs[-2L], d) %*% b)
    expect_equal(
      a$estimate[match(paste0("selection: ", c("age", "educ")), a$term)],
      mean(stats::dnorm(z)) * unname(b)[2:3],
      tolerance = 1e-6
    )
    expect_equal(
      a$estimate[match(paste0("outcome: ", c("exper", "educ")), a$term)],
      unname(stats::coef(fit)[fit$param$index$betaO][2:3]),
      tolerance = 1e-6
    )
    text <- sa_said(sa_text(fit, show_columns = cols))$value
    expect_no_match(text, "Inf\\b|1\\.000")
  }
})

test_that("`ame_type` moves the predictors of the selection equation", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  fits <- list(
    sampleSelection::heckit(sa_s, sa_o, d),
    sampleSelection::selection(sa_s, sa_o, d, weights = d$w)
  )
  weights <- list(rep(1, nrow(d)), d$w)
  for (i in 1:2) {
    w <- weights[[i]]
    # The weights brought to the number of rows, whole numbers or not: the
    # same standard deviation in the two equations.
    v <- w / mean(w)
    sd_w <- function(x) {
      sqrt(sum(v * (x - stats::weighted.mean(x, v))^2) / (nrow(d) - 1))
    }
    for (type in c("unit", "sd")) {
      step <- function(x) if (type == "unit") 1 else sd_w(d[[x]])
      got <- sa_ame(fits[[i]], ame_type = type)
      for (x in c("age", "educ")) {
        want <- sa_move(fits[[i]], "selection", sa_s, d, x, step(x), w = w)
        a <- got[got$term == paste0("selection: ", x), ]
        expect_equal(a$estimate, want$est, tolerance = 1e-8, label = x)
        expect_equal(a$std.error, want$se, tolerance = 5e-3, label = x)
      }
      b <- stats::coef(fits[[i]])[fits[[i]]$param$index$betaO][["educ"]]
      a <- got[got$term == "outcome: educ", ]
      expect_equal(a$estimate, b * step("educ"), tolerance = 1e-8)
    }
  }
})

test_that("a transformation at the edge of its domain follows the single rule", {
  skip_if_no_sa()
  d <- sa_data()
  expect_gt(sum(d$exper == 0), 0L)
  fs <- lfp ~ sqrt(exper) + age + educ
  fo <- wage ~ sqrt(exper) + educ
  fit <- sampleSelection::selection(fs, fo, d)
  # No slope at 0, in either equation: named, emptied, noted.
  got <- sa_said(sa_long(fit))
  expect_length(got$said, 2L)
  for (eq in c("selection", "outcome")) {
    expect_match(
      got$said,
      sprintf(
        "No AME for `exper` (%s equation): the prediction of the model does",
        eq
      ),
      fixed = TRUE,
      all = FALSE
    )
    a <- sa_row(got$value, paste0(eq, ": sqrt(exper)"), "ame")
    expect_true(is.na(a$estimate) && is.na(a$std.error))
    expect_false(is.na(sa_row(got$value, paste0(eq, ": educ"), "ame")$estimate))
  }
  text <- sa_said(sa_text(fit, show_columns = c("b", "ame")))$value
  expect_match(text, "values at the edge of the domain", fixed = TRUE)
  # One year more is defined.
  expect_no_warning(unit <- sa_ame(fit, ame_type = "unit"))
  for (eq in c("selection", "outcome")) {
    f <- if (eq == "selection") fs else fo
    link <- if (eq == "selection") stats::pnorm else identity
    want <- sa_move(fit, eq, f, d, "exper", 1, link)
    a <- unit[unit$term == paste0(eq, ": sqrt(exper)"), ]
    expect_equal(a$estimate, want$est, tolerance = 1e-8)
    expect_equal(a$std.error, want$se, tolerance = 5e-3)
  }
})

test_that("a logarithm has its AME on the rows where it exists", {
  skip_if_no_sa()
  d <- sa_data()
  pos <- d[d$exper > 0, ]
  # selection() leaves out the rows without a logarithm: all of them in the
  # selection equation, the selected ones alone in the outcome equation.
  fs <- lfp ~ log(exper) + age + educ
  start <- sa_start(sampleSelection::heckit(fs, wage ~ educ, pos))
  a <- sampleSelection::selection(fs, wage ~ educ, d, start = start)
  expect_identical(as.integer(a$param$nObs), nrow(pos))
  fo <- wage ~ log(exper) + educ
  start <- sa_start(sampleSelection::heckit(lfp ~ age + educ, fo, pos))
  b <- sampleSelection::selection(lfp ~ age + educ, fo, d, start = start)
  expect_identical(
    as.integer(b$param$nObs),
    sum(d$lfp == 0 | d$exper > 0)
  )
  expect_no_warning(slope <- list(sa_ame(a), sa_ame(b)))
  z <- drop(stats::model.matrix(fs[-2L], pos) %*% stats::coef(a)[1:4])
  expect_equal(
    slope[[1L]]$estimate[slope[[1L]]$term == "selection: log(exper)"],
    mean(stats::dnorm(z) * stats::coef(a)[[2L]] / pos$exper),
    tolerance = 1e-4
  )
  expect_equal(
    slope[[2L]]$estimate[slope[[2L]]$term == "outcome: log(exper)"],
    mean(stats::coef(b)[[5L]] / pos$exper),
    tolerance = 1e-4
  )
  unit <- sa_ame(a, ame_type = "unit")
  want <- sa_move(a, "selection", fs, pos, "exper", 1)
  got <- unit[unit$term == "selection: log(exper)", ]
  expect_equal(got$estimate, want$est, tolerance = 1e-8)
  expect_equal(got$std.error, want$se, tolerance = 5e-3)
  unit <- sa_ame(b, ame_type = "unit")
  want <- sa_move(b, "outcome", fo, pos, "exper", 1, identity)
  got <- unit[unit$term == "outcome: log(exper)", ]
  expect_equal(got$estimate, want$est, tolerance = 1e-8)
  expect_equal(got$std.error, want$se, tolerance = 5e-3)
})

test_that("the warnings name the equation, and the model in a table of several", {
  skip_if_no_sa()
  d <- sa_data()
  fit <- sampleSelection::selection(
    lfp ~ educ + age,
    wage ~ I(educ > 12) + exper,
    d
  )
  got <- sa_said(sa_long(fit))
  expect_length(got$said, 1L)
  expect_match(got$said, "^No AME for `educ` \\(outcome equation\\): the pred")
  expect_false(is.na(sa_row(got$value, "selection: educ", "ame")$estimate))
  # Beside a fit whose data changed.
  e <- d
  other <- sampleSelection::selection(
    lfp ~ educ + age,
    wage ~ educ + exper,
    e,
    start = c(-0.8, 0.1, -0.01, -5, 0.5, 0.02, 3, 0)
  )
  e$educ <- 2 * e$educ
  cols <- c("b", "ame")
  got <- sa_said(table_regression(list(fit, B = other), show_columns = cols))
  expect_length(got$said, 2L)
  expect_match(
    got$said[1L],
    "^No AME for `educ` \\(Model 1, outcome equation\\):"
  )
  expect_match(
    got$said[2L],
    "^AME of this `selection` fit \\(B\\) not computed:"
  )
})

test_that("`ame_type` moves the predictors of the outcome equation", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data(gaps = TRUE)
  fit <- sampleSelection::selection(sa_s, sa_o, d)
  b <- stats::coef(fit)[fit$param$index$betaO][["exper"]]
  known <- !is.na(d$exper) & !is.na(d$age)
  unit <- sa_row(sa_long(fit, ame_type = "unit"), "outcome: exper", "ame")
  expect_equal(unit$estimate, b, tolerance = 1e-7)
  by_sd <- sa_row(sa_long(fit, ame_type = "sd"), "outcome: exper", "ame")
  expect_equal(by_sd$estimate, b * stats::sd(d$exper[known]), tolerance = 1e-7)
})

test_that("the note says what the AME of each equation is", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  ml <- sampleSelection::selection(sa_s, sa_o, d)
  two <- sampleSelection::heckit(sa_s, sa_o, d)
  en <- paste(
    "AME of the outcome equation: computed on the expected outcome in the",
    "whole population, observed or not. AME of the selection equation:",
    "computed on the probability of being observed."
  )
  cols <- c("b", "ame")
  text <- sa_text(ml, show_columns = cols)
  expect_match(text, en, fixed = TRUE)
  # The equations share the column of a response category, and the AME are on
  # none.
  expect_match(text, "AME = average marginal effect;", fixed = TRUE)
  expect_match(sa_text(two, show_columns = cols), en, fixed = TRUE)
  expect_no_match(sa_text(ml), "being observed", fixed = TRUE)
  # An equation without AME has no sentence.
  bare <- sampleSelection::selection(lfp ~ age + educ, wage ~ 1, d)
  text <- sa_text(bare, show_columns = cols)
  expect_match(text, "probability of being observed.", fixed = TRUE)
  expect_no_match(text, "whole population", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    sa_text(ml, show_columns = cols),
    paste0(
      "AME de l'\u00e9quation de r\u00e9sultat : calcul\u00e9 sur ",
      "l'esp\u00e9rance du r\u00e9sultat dans toute la population, ",
      "observ\u00e9 ou non."
    ),
    fixed = TRUE
  )
})

test_that("a warning on one equation names the fit, not its stand-in", {
  skip_if_no_sa()
  d <- sa_data()
  fit <- sampleSelection::selection(lfp ~ age + d$educ, wage ~ exper, d)
  expect_warning(
    lo <- sa_long(fit),
    paste(
      "AME of this `selection` fit (selection equation) not computed: its",
      "formula reads `d$educ`"
    ),
    fixed = TRUE
  )
  # The other equation keeps its AME.
  a <- lo[lo$estimate_type == "ame", ]
  expect_identical(a$term, "outcome: exper")
})

# ---- What is refused --------------------------------------------------------

test_that("a treatment-effects model has no AME, and the reason is given", {
  skip_if_no_sa()
  sa_formulas()
  d <- sa_data()
  fit <- sampleSelection::treatReg(lfp ~ age + educ, faminc ~ lfp + educ, d)
  cols <- c("b", "ame")
  e <- expect_error(
    table_regression(fit, show_columns = cols),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "treatment-effects model", fixed = TRUE)
  ml <- sampleSelection::selection(sa_s, sa_o, d)
  expect_warning(
    table_regression(list(ml, fit), show_columns = cols),
    "not for a treatment-effects model",
    class = "spicy_fallback"
  )
})

test_that("an outcome observed in intervals has no AME", {
  skip_if_no_sa()
  # A few rows: this fit is slow.
  d <- sa_data()[seq(1, 753, by = 4), ]
  cuts <- c(0, 2, 4, 6, 30)
  d$band <- cut(d$wage, cuts)
  d$band[d$lfp == 0] <- NA
  fit <- sampleSelection::selection(
    lfp ~ age + faminc + educ,
    band ~ exper + educ,
    d,
    boundaries = cuts
  )
  expect_identical(fit$outcomeVar, "interval")
  e <- expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(e), "observed in intervals", fixed = TRUE)
})
