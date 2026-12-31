# A column that holds several values per row and that the model does not read,
# such as a `Surv` or a data frame, leaves the AME as they are without it.
# marginaleffects makes a data.table of the data, which fails on some of them.

wide_data <- function() {
  withr::local_seed(42)
  n <- 240L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    day = as.Date("2026-01-01") + sample(0:90, n, TRUE),
    id = factor(rep(1:24, each = 10L)),
    w = stats::runif(n, 0.5, 2)
  )
  eta <- 0.5 * d$x + (d$g == "b") / 2
  d$y <- eta + 0.4 * stats::rnorm(24L)[d$id] + stats::rnorm(n)
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  d$level <- cut(
    eta + stats::rlogis(n),
    c(-Inf, -0.5, 1, Inf),
    labels = c("low", "mid", "high"),
    ordered_result = TRUE
  )
  d$time <- stats::rexp(n, exp(eta))
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

wide_columns <- function(d) {
  list(
    surv = survival::Surv(d$time, d$event),
    frame = data.frame(a = d$x, b = d$w),
    lt = as.POSIXlt(as.POSIXct("2026-01-01", tz = "UTC") + 3600 * d$w),
    matrix = cbind(a = d$x, b = d$w),
    list = lapply(d$w, function(v) c(v, v)),
    rows = I(lapply(d$w, function(v) c(v, v)))
  )
}

# The AME of the fit `call` makes on `d`, each with its standard error.
wide_ame <- function(call, d) {
  fit <- suppressMessages(eval(call))
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long")
  )
  rows <- rows[rows$estimate_type == "ame" & !rows$is_reference %in% TRUE, ]
  rows[c("term", "outcome_level", "estimate", "std.error")]
}

# They are the same, without a warning, beside each column of `types`.
expect_same_ame <- function(call, types) {
  d <- wide_data()
  alone <- wide_ame(call, d)
  expect_gt(nrow(alone), 0L)
  expect_true(all(is.finite(alone$estimate)))
  for (type in types) {
    near <- d
    near[[type]] <- wide_columns(d)[[type]]
    info <- paste(type, "beside", deparse1(call))
    expect_no_warning(rows <- wide_ame(call, near))
    expect_equal(rows, alone, tolerance = 1e-3, ignore_attr = TRUE, info = info)
  }
}

test_that("a column the model does not read leaves the AME of a lm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survival")
  expect_same_ame(
    quote(lm(y ~ x + g, data = d)),
    c("surv", "frame", "lt", "matrix", "list", "rows")
  )
  # A date is put in numbers first.
  expect_same_ame(quote(lm(y ~ day + g, data = d)), c("surv", "matrix"))
  expect_same_ame(quote(lm(y ~ log(w) + g, data = d)), "surv")
})

test_that("a column the model does not read leaves the AME of other fits", {
  skip_on_cran()
  for (pkg in c(
    "marginaleffects",
    "survival",
    "lme4",
    "nlme",
    "MASS",
    "mgcv",
    "fixest",
    "survey"
  )) {
    skip_if_not_installed(pkg)
  }
  for (call in list(
    quote(glm(z ~ x + g, family = binomial, data = d)),
    quote(lme4::lmer(y ~ x + g + (1 | id), data = d)),
    quote(nlme::gls(y ~ x + g, data = d)),
    quote(MASS::polr(level ~ x + g, data = d, Hess = TRUE)),
    quote(mgcv::gam(y ~ s(x) + g, data = d)),
    quote(fixest::feols(y ~ x + g, data = d)),
    quote(survey::svyglm(
      y ~ x + g,
      design = survey::svydesign(ids = ~id, weights = ~w, data = d)
    ))
  )) {
    expect_same_ame(call, "surv")
  }
})

# The route of the Bayesian fits, whose data go to marginaleffects as they are.
test_that("the call of marginaleffects leaves such a column out", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("survival")
  d <- wide_data()
  near <- d
  near$surv <- wide_columns(d)$surv
  alone <- .spicy_avg_ame(stats::lm(y ~ x + g, data = d), "slope")
  fit <- stats::lm(y ~ x + g, data = near)
  for (newdata in list(NULL, near)) {
    got <- .spicy_avg_ame(fit, "slope", newdata = newdata)
    expect_equal(got$contrast, alone$contrast)
    expect_equal(got$estimate, alone$estimate, tolerance = 1e-6)
    expect_equal(got$std.error, alone$std.error, tolerance = 1e-3)
  }
})

# marginaleffects warns that data of more than 100 columns are slow.
test_that("the data may have many columns", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- wide_data()
  near <- d
  near[paste0("item", 1:100)] <- 0
  for (call in list(
    quote(lm(y ~ x + g, data = d)),
    quote(glm(z ~ x + g, family = binomial, data = d))
  )) {
    expect_no_warning(rows <- wide_ame(call, near))
    expect_equal(rows, wide_ame(call, d), tolerance = 1e-3)
  }
})

test_that("a survival outcome held as a column of the data has its AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survival")
  d <- wide_data()
  d$surv <- wide_columns(d)$surv
  apart <- wide_ame(
    quote(survival::survreg(survival::Surv(time, event) ~ x + g, data = d)),
    d
  )
  expect_equal(nrow(apart), 3L)
  expect_no_warning(
    held <- wide_ame(quote(survival::survreg(surv ~ x + g, data = d)), d)
  )
  expect_equal(held, apart, tolerance = 1e-3, ignore_attr = TRUE)
})

# The columns the model reads stay: predict() needs them.
test_that("a matrix the model reads is kept in the data of the AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survival")
  d <- wide_data()
  columns <- wide_columns(d)
  d$matrix <- columns$matrix
  d$surv <- columns$surv
  got <- wide_ame(quote(lm(y ~ matrix + g, data = d)), d)
  own <- wide_ame(quote(lm(y ~ x + w + g, data = d)), d)
  levels <- c("gb", "gc")
  expect_true(all(levels %in% own$term))
  expect_equal(
    got$estimate[match(levels, got$term)],
    own$estimate[match(levels, own$term)],
    tolerance = 1e-6
  )
})
