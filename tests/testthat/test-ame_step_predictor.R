# A numeric predictor that enters the formula through a step (`I(x <= c)`,
# `x > c`, cut(), findInterval(), ifelse()) makes the prediction jump at
# the threshold: its average slope is not defined, and under
# `ame_type = "slope"` its AME cells stay empty, with a warning and a note
# (.ame_step_check(), R/regression_ame.R). A continuous prediction (a
# hinge, pmax(), a spline, a transform, an interaction, a threshold beyond
# the data) keeps the slope of marginaleffects::avg_slopes().

# Invented data: x on a grid of halves, 12 rows on the threshold 5.
step_data <- function(n = 240L, seed = 20261212L) {
  set.seed(seed)
  d <- data.frame(
    x = sample(seq(0, 10, by = 0.5), n, replace = TRUE),
    z = stats::rnorm(n),
    g = factor(rep(sprintf("g%02d", 1:12), length.out = n))
  )
  d$x[1:12] <- 5
  u <- stats::rnorm(12, 0, 0.5)[d$g]
  d$y <- 1 + 0.3 * d$x + 0.8 * (d$x > 5) + 0.5 * d$z + u + stats::rnorm(n)
  d$yb <- stats::rbinom(n, 1, stats::plogis(-1.5 + 0.2 * d$x + 0.8 * (d$x > 5)))
  d$yo <- cut(
    d$y,
    stats::quantile(d$y, c(0, 1 / 3, 2 / 3, 1)),
    include.lowest = TRUE,
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$w <- stats::runif(n, 0.5, 2)
  d
}

# The table of `fit` with its AME columns: the AME rows, the note and the
# number of warnings of the guard (muffled; any other warning leaks).
step_tab <- function(fit, ...) {
  n_warn <- 0L
  tab <- withCallingHandlers(
    table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se", "ame_ci", "ame_p"),
      ...
    ),
    spicy_undefined_stat = function(w) {
      n_warn <<- n_warn + 1L
      invokeRestart("muffleWarning")
    }
  )
  long <- attr(tab, "spicy_long")
  list(
    ame = long[
      long$estimate_type == "ame" & !long$is_reference,
      ,
      drop = FALSE
    ],
    note = paste(attr(tab, "note"), collapse = " "),
    n_warn = n_warn
  )
}

step_cols <- c("estimate", "se", "ci_low", "ci_high", "p_value")

expect_step_blank <- function(res, var = "x") {
  rows <- res$ame[grepl(paste0("(^|: )", var, "$"), res$ame$term), step_cols]
  expect_gt(nrow(rows), 0L)
  expect_true(all(is.na(as.matrix(rows))))
  expect_identical(res$n_warn, 1L)
  expect_match(
    res$note,
    "AME not shown for a predictor modeled with a threshold",
    fixed = TRUE
  )
}

# `row`: the term the AME of `var` is shown on.
expect_slope_kept <- function(res, fit, var = "x", tol = 1e-7, row = var) {
  me <- suppressWarnings(marginaleffects::avg_slopes(fit, variables = var))
  got <- res$ame[res$ame$term == row, , drop = FALSE]
  expect_equal(got$estimate, me$estimate, tolerance = tol)
  expect_equal(got$se, me$std.error, tolerance = 1e-5)
  expect_identical(res$n_warn, 0L)
  expect_no_match(res$note, "modeled with a threshold", fixed = TRUE)
}

test_that("a step in the formula empties the AME of the predictor (lm)", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- step_data()
  forms <- list(
    y ~ x + I(x <= 5) + z,
    y ~ x + ifelse(x > 5, 1, 0) + z,
    # The row of a transformed term (named by the formula on the lm
    # route) is the row of its variable.
    y ~ log(x + 1) + I(x > 5) + z
  )
  for (f in forms) {
    fit <- lm(f, data = d)
    res <- step_tab(fit)
    expect_step_blank(res)
    # The other predictor keeps its slope.
    me <- marginaleffects::avg_slopes(fit, variables = "z")
    expect_equal(
      res$ame$estimate[res$ame$term == "z"],
      me$estimate,
      tolerance = 1e-7
    )
  }
})

test_that("one warning names every predictor of a model with two steps", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- step_data()
  fit <- lm(y ~ x + I(x <= 5) + z + I(z > 0), data = d)
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame")),
    "No AME for `x`, `z`.*each of them",
    class = "spicy_undefined_stat"
  )
})

test_that("a continuous prediction keeps the slope of avg_slopes()", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  skip_if_not_installed("splines")
  d <- step_data()
  forms <- list(
    y ~ x + I((x - 5) * (x > 5)) + z,
    y ~ x + pmax(x - 5, 0) + z,
    y ~ poly(x, 2) + z,
    y ~ splines::ns(x, 3) + z,
    y ~ x * z
  )
  for (f in forms) {
    fit <- lm(f, data = d)
    expect_slope_kept(step_tab(fit), fit)
  }
  fit <- lm(y ~ log(x + 1) + z, data = d)
  expect_slope_kept(step_tab(fit), fit, row = "log(x + 1)")
  # A threshold beyond the observed values: no jump on the data.
  fit <- lm(y ~ x + ifelse(x > 20, 0, z), data = d)
  expect_slope_kept(step_tab(fit), fit)
  fit <- glm(yb ~ x + ifelse(x > 20, 0, z), family = binomial, data = d)
  expect_slope_kept(step_tab(fit), fit)
})

test_that("the guard covers the glm, the cluster-robust lm and two models", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  skip_if_not_installed("clubSandwich")
  d <- step_data()
  g1 <- glm(yb ~ x + I(x <= 5) + z, family = binomial, data = d)
  expect_step_blank(step_tab(g1))
  # The closed-form contrast of an lm under CR2.
  l1 <- lm(y ~ x + I(x <= 5) + z, data = d)
  res <- step_tab(l1, vcov = "CR2", cluster = d$g)
  expect_step_blank(res)
  expect_false(all(is.na(res$ame$estimate[res$ame$term == "z"])))
  # Two models: the step model loses its slope, the other keeps it.
  g2 <- glm(yb ~ x + z, family = binomial, data = d)
  res <- step_tab(list(g1, g2))
  a <- res$ame[res$ame$term == "x", , drop = FALSE]
  expect_identical(nrow(a), 2L)
  expect_true(is.na(a$estimate[1L]))
  expect_equal(
    a$estimate[2L],
    marginaleffects::avg_slopes(g2, variables = "x")$estimate,
    tolerance = 1e-7
  )
  expect_identical(res$n_warn, 1L)
  expect_match(res$note, "modeled with a threshold", fixed = TRUE)
})

test_that("ame_type = \"unit\" keeps the comparison of avg_comparisons()", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- step_data()
  fit <- glm(yb ~ x + I(x <= 5) + z, family = binomial, data = d)
  res <- step_tab(fit, ame_type = "unit")
  me <- marginaleffects::avg_comparisons(
    fit,
    variables = list(x = function(x) data.frame(lo = x, hi = x + 1))
  )
  got <- res$ame[res$ame$term == "x", , drop = FALSE]
  expect_equal(got$estimate, me$estimate, tolerance = 1e-7)
  expect_equal(got$se, me$std.error, tolerance = 1e-5)
  expect_identical(res$n_warn, 0L)
  expect_no_match(res$note, "modeled with a threshold", fixed = TRUE)
})

test_that("an increase out of the classes of cut() has no AME, and says so", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- step_data()
  d$id <- rep(1:20, length.out = nrow(d))
  top <- max(d$x)
  tab <- function(fit, ...) {
    x <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long",
      ...
    ))
    x[x$estimate_type == "ame" & !x$is_reference, ]
  }
  routes <- list(list())
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    routes <- c(routes, list(list(vcov = "CR2", cluster = ~id)))
  }
  ends <- c(top + 0.1, Inf)
  fit <- lm(y ~ cut(x, c(-20, 5, ends[1])) + z, data = d)
  open <- lm(y ~ cut(x, c(-20, 5, ends[2])) + z, data = d)
  for (args in routes) {
    for (type in c("unit", "sd")) {
      with_type <- function(fit) {
        do.call(tab, c(list(fit, ame_type = type), args))
      }
      said <- expect_warning(
        got <- with_type(fit),
        class = "spicy_undefined_stat"
      )
      expect_match(
        conditionMessage(said),
        "No AME for `x`: the prediction of the model does not exist one",
        fixed = TRUE
      )
      expect_match(conditionMessage(said), "a last break of `Inf`")
      expect_equal(got$term, "z")
      expect_false(anyNA(got$estimate))
      expect_no_warning(got <- with_type(open))
      expect_setequal(got$term, c("x", "z"))
      expect_false(anyNA(got$estimate))
    }
  }
  # With a term of its own, `x` keeps its row, empty.
  both <- glm(
    yb ~ x + cut(x, c(-20, 5, ends[1])) + z,
    family = binomial,
    data = d
  )
  expect_warning(got <- tab(both, ame_type = "unit"), "No AME for `x`")
  expect_equal(
    is.na(got$estimate[match(c("x", "z"), got$term)]),
    c(TRUE, FALSE)
  )
  # A 0/1 predictor goes from 0 to 1, within the classes, on their row.
  d$h <- rep(0:1, length.out = nrow(d))
  expect_no_warning(
    got <- tab(lm(y ~ cut(h, c(-1, 0, 1)) + z, data = d), ame_type = "unit")
  )
  expect_setequal(got$term, c("cut(h, c(-1, 0, 1))(0,1]", "z"))
  expect_false(anyNA(got$estimate))
})

test_that("a variable that moves no prediction has no AME row", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- step_data()
  d$g <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
  d$id <- rep(1:20, length.out = nrow(d))
  ame <- function(fit, ...) {
    x <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long",
      ...
    ))
    x[x$estimate_type == "ame" & !x$is_reference, ]
  }
  fit <- lm(y ~ reorder(g, x) + z, data = d)
  expect_false("x" %in% ame(fit)$term)
  expect_equal(sum(!is.na(ame(fit)$estimate)), 3L)
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    got <- ame(fit, vcov = "CR2", cluster = ~id)
    expect_false("x" %in% got$term)
    expect_equal(got$estimate, ame(fit)$estimate, tolerance = 1e-6)
  }
  skip_if_not_installed("fixest")
  # sunab() is looked up where the formula was written.
  withr::local_package("fixest")
  b <- fixest::base_stagg
  b$g <- factor(rep_len(c("u", "v"), nrow(b)))
  # Without another factor, predict() of a sunab() fit fails.
  fit <- fixest::feols(
    y ~ x1 + g + sunab(year_treated, year) | id + year,
    b,
    notes = FALSE
  )
  for (type in c("slope", "unit")) {
    expect_equal(unique(ame(fit, ame_type = type)$term), c("x1", "gv"))
  }
  # coef() has one coefficient per period, vcov() one per cohort and period.
  for (fit in list(fit, summary(fit, vcov = "hetero"))) {
    expect_no_warning(got <- ame(fit))
    own <- fixest::se(fit)[c("x1", "gv")]
    expect_equal(got$std.error, unname(own), tolerance = 1e-4)
  }
  fit <- fixest::feols(
    y ~ sunab(year_treated, year) | id + year,
    b,
    notes = FALSE
  )
  expect_warning(
    table_regression(fit, show_columns = c("b", "ame")),
    "no predictor outside its fixed effects and `sunab()`",
    fixed = TRUE
  )
})

test_that("the AME of factor(k, labels = ) are on the rows of its labels", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- step_data()
  d$k <- rep(1:3, length.out = nrow(d))
  d$g <- factor(d$k, labels = c("2", "3", "1"))
  d$id <- rep(1:20, length.out = nrow(d))
  ame <- function(fit, ...) {
    x <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long",
      ...
    ))
    x <- x[x$estimate_type == "ame" & !is.na(x$factor_level), ]
    x[c("factor_level", "estimate", "std.error", "df")]
  }
  routes <- list(list())
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    routes <- c(routes, list(list(vcov = "CR2", cluster = ~id)))
  }
  for (args in routes) {
    for (type in list(
      list(y ~ factor(k, labels = c("2", "3", "1")) + z, y ~ g + z, gaussian),
      list(
        yb ~ factor(k, labels = c("2", "3", "1")) + z,
        yb ~ g + z,
        binomial
      )
    )) {
      fit <- function(f) {
        if (identical(type[[3]], binomial)) {
          glm(f, binomial, d)
        } else {
          lm(f, d)
        }
      }
      got <- do.call(ame, c(list(fit(type[[1]])), args))
      want <- do.call(ame, c(list(fit(type[[2]])), args))
      expect_equal(want$factor_level, c("2", "3", "1"))
      expect_equal(got$factor_level, want$factor_level)
      expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
      expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
      expect_equal(got$df, want$df, tolerance = 1e-3)
    }
  }
})

test_that("the mixed, ordinal, multinomial and survey routes", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  skip_if_not_installed("lme4")
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("survey")
  d <- step_data()
  m <- lme4::lmer(y ~ x + I(x <= 5) + z + (1 | g), data = d)
  expect_step_blank(step_tab(m, ame_re = "conditional"))
  expect_step_blank(step_tab(m, ame_re = "marginal"))
  mg <- lme4::lmer(y ~ x + pmax(x - 5, 0) + z + (1 | g), data = d)
  expect_slope_kept(step_tab(mg, ame_re = "conditional"), mg)
  # One AME per category, all empty.
  p <- MASS::polr(yo ~ x + I(x <= 5) + z, data = d, Hess = TRUE)
  res <- step_tab(p)
  expect_step_blank(res)
  expect_identical(sum(res$ame$term == "x"), 3L)
  # The multinomial AME, one row per category.
  mn <- nnet::multinom(yo ~ x + I(x <= 5) + z, data = d, trace = FALSE)
  res <- step_tab(mn)
  expect_step_blank(res)
  expect_identical(sum(grepl("(^|: )x$", res$ame$term)), 3L)
  expect_false(anyNA(res$ame$estimate[grepl("(^|: )z$", res$ame$term)]))
  des <- survey::svydesign(ids = ~1, weights = ~w, data = d)
  s <- survey::svyglm(
    yb ~ x + I(x <= 5) + z,
    design = des,
    family = quasibinomial()
  )
  expect_step_blank(step_tab(s))
})

test_that("the note is French in a French table", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  withr::local_options(spicy.language = "fr")
  d <- step_data()
  fit <- lm(y ~ x + I(x <= 5) + z, data = d)
  res <- suppressWarnings(step_tab(fit))
  expect_match(
    res$note,
    "AME non rapporté pour un prédicteur modélisé avec un seuil",
    fixed = TRUE
  )
})

test_that("a test that fails leaves the AME as it is, unless the formula has a step", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  local_mocked_bindings(.ame_prediction_jumps = function(...) stop("boom"))
  d <- step_data()
  # No term piecewise constant in x: the AME stays.
  fit <- lm(y ~ x + I((x - 5) * (x > 5)) + z, data = d)
  res <- step_tab(fit)
  expect_false(anyNA(res$ame$estimate[res$ame$term == "x"]))
  expect_identical(res$n_warn, 0L)
  # I(x <= 5) is: the failed test counts as a jump.
  expect_step_blank(step_tab(lm(y ~ x + I(x <= 5) + z, data = d)))
})

test_that("a predictor entered only through a step has no AME row, and its reason", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- step_data()
  forms <- list(
    y ~ (x > 5) + z,
    y ~ cut(x, c(-1, 5, 11)) + z,
    y ~ findInterval(x, 5) + z,
    y ~ I(x <= 5) + z,
    # Not piecewise constant, but a jump the test finds, and no term of x
    # of its own.
    y ~ ifelse(x > 5, x, 0) + z
  )
  for (f in forms) {
    fit <- lm(f, data = d)
    res <- step_tab(fit)
    expect_false(any(res$ame$term == "x"))
    expect_identical(res$n_warn, 1L)
    expect_match(res$note, "modeled with a threshold", fixed = TRUE)
    me <- marginaleffects::avg_slopes(fit, variables = "z")
    expect_equal(
      res$ame$estimate[res$ame$term == "z"],
      me$estimate,
      tolerance = 1e-7
    )
  }
  # The glm route, the cluster-robust lm route (whose rows keep their
  # attributes) and the marginaleffects route of a polr.
  g <- glm(yb ~ cut(x, c(-1, 5, 11)) + z, family = binomial, data = d)
  res <- step_tab(g)
  expect_false(any(res$ame$term == "x"))
  expect_identical(res$n_warn, 1L)
  skip_if_not_installed("clubSandwich")
  res <- step_tab(
    lm(y ~ cut(x, c(-1, 5, 11)) + z, data = d),
    vcov = "CR2",
    cluster = d$g
  )
  expect_false(any(res$ame$term == "x"))
  expect_identical(sum(res$ame$term == "z"), 1L)
  expect_identical(res$n_warn, 1L)
  skip_if_not_installed("MASS")
  p <- MASS::polr(yo ~ I(x <= 5) + z, data = d, Hess = TRUE)
  res <- step_tab(p)
  expect_false(any(grepl("(^|: )x$", res$ame$term)))
  expect_identical(sum(res$ame$term == "z"), 3L)
})

test_that("a namespaced step call counts as a step, a binary variable never does", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  expect_true(.ame_step_in(quote(base::cut(x, 3)), "x"))
  expect_false(.ame_step_in(quote(base::log(x)), "x"))
  d <- step_data()
  # x through base::cut() only: no AME row of its own.
  res <- step_tab(lm(y ~ base::cut(x, c(-1, 5, 11)) + z, data = d))
  expect_false(any(res$ame$term == "x"))
  expect_identical(res$n_warn, 1L)
  # A 0/1 variable under a comparison has no slope to blank.
  d$b <- as.numeric(d$x > 5)
  fit <- lm(y ~ z + I(b == 1), data = d)
  res <- step_tab(fit)
  expect_identical(res$n_warn, 0L)
  me <- marginaleffects::avg_slopes(fit, variables = "z")
  expect_equal(
    res$ame$estimate[res$ame$term == "z"],
    me$estimate,
    tolerance = 1e-7
  )
})

test_that("a predictor of two values other than 0 and 1 shows no slope of 0", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- step_data()
  d$sex <- rep(1:2, length.out = nrow(d))
  fits <- list(
    lm(y ~ z + I(sex == 1), data = d),
    glm(yb ~ z + ifelse(sex == 1, 0.5, 0), family = binomial, data = d)
  )
  for (fit in fits) {
    res <- step_tab(fit)
    expect_false(any(res$ame$term == "sex"))
    expect_identical(sum(res$ame$term == "z"), 1L)
    expect_identical(res$n_warn, 1L)
    expect_match(res$note, "modeled with a threshold", fixed = TRUE)
  }
})
