# What exp(B) is under each distribution of flexsurvreg(), read off the curves
# of the fit: a ratio of median times, or of hazards or odds at any time.

fx_data <- function() {
  withr::local_seed(3)
  n <- 200L
  d <- data.frame(x = rep(0:1, length.out = n))
  time <- stats::rweibull(n, 1.4, exp(1 + 0.5 * d$x))
  end <- stats::rexp(n, 0.08)
  d$time <- pmin(time, end)
  d$event <- as.integer(time <= end)
  d
}

fx_fit <- function(dist, d) {
  suppressWarnings(flexsurv::flexsurvreg(
    survival::Surv(time, event) ~ x,
    data = d,
    dist = dist
  ))
}

# A curve of the fit at x = 0 and x = 1.
fx_curve <- function(fit, type, time = NULL) {
  at <- summary(
    fit,
    newdata = data.frame(x = 0:1),
    type = type,
    t = time,
    ci = FALSE
  )
  vapply(unname(at), function(s) s$est[1L], 0)
}

# The table under `exponentiate = TRUE`: the header of its column, its value
# for `x`, and its note.
fx_table <- function(fit) {
  x <- table_regression(fit, show_columns = c("b", "ci"), exponentiate = TRUE)
  rows <- broom::tidy(x)
  s <- as_structured(x)
  token <- vapply(s$col_meta, function(m) m$token %||% "", "")
  list(
    head = s$col_meta[[match("b", token)]]$display_label,
    value = rows$estimate[rows$term == "x"],
    note = paste(attr(x, "note"), collapse = " ")
  )
}

fx_rate <- "the survival time is divided by exp(B)"

test_that("exp(B) is a time ratio where the covariates stretch the time", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  d <- fx_data()
  for (dist in c("weibull", "lnorm", "lognormal", "llogis", "gengamma")) {
    fit <- fx_fit(dist, d)
    median <- fx_curve(fit, "median")
    got <- fx_table(fit)
    expect_equal(got$head, "TR", info = dist)
    expect_equal(got$value, median[2L] / median[1L], tolerance = 1e-5)
    expect_no_match(got$note, fx_rate, fixed = TRUE)
  }
  for (dist in c("gengamma.orig", "genf", "genf.orig")) {
    expect_equal(.flexsurv_exp_key(list(), dist), "header_exp_tr")
  }
})

test_that("exp(B) is a hazard ratio under proportional hazards", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  d <- fx_data()
  fits <- lapply(
    c("exp", "exponential", "weibullPH", "gompertz"),
    fx_fit,
    d = d
  )
  spline <- flexsurv::flexsurvspline(
    survival::Surv(time, event) ~ x,
    data = d,
    k = 1,
    scale = "hazard"
  )
  for (fit in c(fits, list(spline))) {
    got <- fx_table(fit)
    expect_equal(got$head, "HR")
    for (t in c(1, 4)) {
      hazard <- fx_curve(fit, "hazard", t)
      expect_equal(got$value, hazard[2L] / hazard[1L], tolerance = 1e-5)
    }
  }
})

test_that("exp(B) is an odds ratio or refused for the other splines", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  d <- fx_data()
  spline <- function(scale) {
    flexsurv::flexsurvspline(
      survival::Surv(time, event) ~ x,
      data = d,
      k = 1,
      scale = scale
    )
  }
  fit <- spline("odds")
  got <- fx_table(fit)
  expect_equal(got$head, "OR")
  for (t in c(1, 4)) {
    s <- fx_curve(fit, "survival", t)
    odds <- (1 - s) / s
    expect_equal(got$value, odds[2L] / odds[1L], tolerance = 1e-5)
  }
  expect_error(fx_table(spline("normal")), class = "spicy_invalid_input")
})

test_that("exp(B) of a gamma divides the time, and the note says it", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  d <- fx_data()
  fit <- fx_fit("gamma", d)
  median <- fx_curve(fit, "median")
  got <- fx_table(fit)
  expect_equal(got$head, "exp(B)")
  expect_equal(got$value, median[1L] / median[2L], tolerance = 1e-5)
  expect_match(got$note, fx_rate, fixed = TRUE)
  # Beside another distribution too, and in a French table.
  both <- table_regression(list(fx_fit("weibull", d), fit), exponentiate = TRUE)
  expect_match(
    paste(attr(both, "note"), collapse = " "),
    fx_rate,
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    fx_table(fit)$note,
    "le temps de survie est divis\u00e9 par exp(B)",
    fixed = TRUE
  )
})

test_that("exp(B) of a distribution of the user has no other name", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("broom")
  own <- list(
    name = "own",
    pars = "rate",
    location = "rate",
    transforms = c(log),
    inv.transforms = c(exp),
    inits = function(t) 1 / mean(t)
  )
  fit <- flexsurv::flexsurvreg(
    survival::Surv(time, event) ~ x,
    data = fx_data(),
    dist = own,
    dfns = list(d = stats::dexp, p = stats::pexp)
  )
  got <- fx_table(fit)
  expect_equal(got$head, "exp(B)")
  expect_no_match(got$note, fx_rate, fixed = TRUE)
})
