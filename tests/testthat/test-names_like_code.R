# A column whose name holds ":" or "(" (`Age: years`, `Weight (kg)`) is no
# interaction and no transformed term: its table is that of the same model with
# plain names.

# The plain names of the columns, and those they are given.
nc_names <- c(
  Age__years = "Age: years",
  Weight__kg_ = "Weight (kg)",
  Arm__group = "Arm: group",
  Smokes__y_n_ = "Smokes (y/n)"
)

nc_data <- function() {
  withr::local_seed(19)
  n <- 240L
  d <- data.frame(
    Age__years = stats::rnorm(n, 50, 9),
    Weight__kg_ = stats::rnorm(n, 70, 12),
    Arm__group = factor(rep(c("a", "b", "c"), length.out = n)),
    Smokes__y_n_ = rep(c(TRUE, FALSE, FALSE, TRUE, FALSE), length.out = n),
    id = factor(rep(1:24, each = 10L))
  )
  eta <- 0.05 * (d$Age__years - 50) + 0.6 * (d$Arm__group == "b")
  d$y <- eta + stats::rnorm(n) + 0.4 * stats::rnorm(24L)[d$id]
  d$z <- as.integer(eta + stats::rlogis(n) > 0)
  # Zeros that go by age, for the model of zero inflation.
  one <- stats::plogis(0.8 - 0.06 * (d$Age__years - 50))
  d$count <- stats::rpois(n, exp(0.7 + eta / 2)) * stats::rbinom(n, 1L, one)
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

# The long table of the fit `call` makes on data under these names, or on the
# plain ones.
nc_table <- function(call, named, ...) {
  d <- nc_data()
  if (named) {
    at <- match(names(nc_names), names(d))
    names(d)[at] <- nc_names
    call <- do.call(substitute, list(call, lapply(nc_names, as.name)))
  }
  fit <- suppressMessages(eval(call))
  rows <- as.data.frame(table_regression(fit, ..., output = "long"))
  for (nm in names(nc_names)) {
    for (col in c("term", "factor_term", "factor_level")) {
      rows[[col]] <- gsub(
        paste0("`", nc_names[[nm]], "`"),
        nm,
        rows[[col]],
        fixed = TRUE
      )
    }
  }
  rows
}

nc_expect_same <- function(call, ..., show_columns = c("b", "ame")) {
  info <- deparse1(call)
  want <- nc_table(call, FALSE, show_columns = show_columns, ...)
  expect_no_warning(
    got <- nc_table(call, TRUE, show_columns = show_columns, ...)
  )
  shown <- want$estimate_type != "B" & !is.na(want$estimate)
  expect_gt(sum(shown), 0L)
  same <- c("term", "estimate_type", "factor_term", "factor_level")
  expect_equal(got[same], want[same], ignore_attr = TRUE, info = info)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-5, info = info)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-3, info = info)
}

test_that("the AME of a lm or a glm go by columns named like code", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("clubSandwich")
  linear <- quote(lm(y ~ Age__years + Weight__kg_ + Arm__group, d))
  nc_expect_same(linear)
  nc_expect_same(linear, vcov = "CR2", cluster = ~id)
  nc_expect_same(linear, ame_type = "unit")
  nc_expect_same(quote(lm(y ~ Age__years * Arm__group + Smokes__y_n_, d)))
  nc_expect_same(quote(
    glm(z ~ log(Age__years) + Arm__group + Smokes__y_n_, binomial, d)
  ))
})

test_that("the AME of the other classes go by columns named like code", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (pkg in c(
    "lme4",
    "glmmTMB",
    "MASS",
    "ordinal",
    "nnet",
    "survival",
    "survey",
    "fixest"
  )) {
    skip_if_not_installed(pkg)
  }
  for (call in list(
    # An S4 fit takes no class before its own.
    quote(lme4::lmer(y ~ Age__years + Arm__group + (1 | id), d)),
    quote(glmmTMB::glmmTMB(
      count ~ Age__years + Arm__group,
      ziformula = ~Age__years,
      family = stats::poisson(),
      data = d
    )),
    # marginaleffects takes the scale of these by the first class of the fit.
    quote(MASS::polr(level ~ Age__years + Arm__group, d, Hess = TRUE)),
    quote(ordinal::clm(level ~ Age__years + Arm__group, data = d)),
    quote(nnet::multinom(level ~ Age__years + Arm__group, d, trace = FALSE)),
    quote(survey::svyolr(
      level ~ Age__years + Arm__group,
      survey::svydesign(ids = ~id, weights = ~1, data = d)
    )),
    quote(survival::survreg(
      survival::Surv(time, event) ~ Age__years + Arm__group,
      d
    )),
    quote(fixest::feols(y ~ Age__years * Arm__group, d))
  )) {
    nc_expect_same(call)
  }
})

test_that("a column named like code is no interaction in a standardized table", {
  skip_on_cran()
  main <- quote(lm(y ~ Age__years + Weight__kg_ + Arm__group, d))
  for (method in c("refit", "posthoc", "basic", "smart")) {
    nc_expect_same(main, show_columns = c("b", "beta"), standardized = method)
  }
  d <- nc_data()
  names(d)[match(names(nc_names), names(d))] <- nc_names
  read <- function(formula) {
    detect_non_additive_terms(lm(formula, d))[c("interactions", "transforms")]
  }
  none <- character(0)
  expect_equal(
    read(y ~ `Age: years` + `Weight (kg)`),
    list(interactions = none, transforms = none)
  )
  expect_equal(read(y ~ 1), list(interactions = none, transforms = none))
  expect_equal(
    read(y ~ log(`Weight (kg)`) + `Age: years`:`Arm: group`),
    list(
      interactions = "`Age: years`:`Arm: group`",
      transforms = "log(`Weight (kg)`)"
    )
  )
  # A label that does not parse is a name.
  expect_false(.is_transform("my var"))
})

test_that("a column named like code is kept, dropped and labelled by its name", {
  skip_on_cran()
  d <- nc_data()
  names(d)[match(names(nc_names), names(d))] <- nc_names
  attr(d[["Age: years"]], "label") <- "Age at entry"
  attr(d[["Weight (kg)"]], "label") <- "Body weight"
  fit <- lm(y ~ `Age: years` + `Weight (kg)` + `Arm: group`, d)
  terms <- function(...) {
    rows <- as.data.frame(table_regression(fit, ..., output = "long"))
    setdiff(rows$term[rows$estimate_type == "B"], "(Intercept)")
  }
  arm <- paste0("`Arm: group`", c("a", "b", "c"))
  expect_equal(terms(keep = "Weight (kg)"), "`Weight (kg)`")
  expect_equal(terms(keep = "Arm: group"), arm)
  expect_equal(
    terms(drop = c("Weight (kg)", "Arm: group")),
    "`Age: years`"
  )
  shown <- function(...) {
    trimws(as_structured(table_regression(fit, ...))$body[[1L]])
  }
  expect_true(all(c("Age at entry", "Body weight") %in% shown(labels = TRUE)))
  expect_true("Kilos" %in% shown(labels = c("Weight (kg)" = "Kilos")))
})
