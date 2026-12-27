# What table_regression() refuses among the objects and the fits of
# multiply imputed data (R/regression_pool.R).

pool_data <- function(m = 3L) {
  suppressWarnings(mice::mice(
    mice::nhanes2,
    m = m,
    seed = 1,
    print = FALSE
  ))
}

test_that("the pooled object and the imputed data are refused with the way out", {
  skip_on_cran()
  skip_if_not_installed("mice")
  imp <- pool_data()
  fits <- with(imp, lm(chl ~ bmi + age))
  for (fb in list(NULL, "broom")) {
    err <- expect_error(
      table_regression(mice::pool(fits), fallback = fb),
      class = "spicy_unsupported"
    )
    expect_match(
      conditionMessage(err),
      "Pass the object that `with()` returned",
      fixed = TRUE
    )
    expect_false(grepl("fallback", conditionMessage(err), fixed = TRUE))
  }
  err <- expect_error(table_regression(imp), class = "spicy_unsupported")
  expect_match(conditionMessage(err), "with(imp, lm(y ~ x))", fixed = TRUE)
  err <- expect_error(
    table_regression_uv(imp, outcome = chl, predictors = c(bmi, age)),
    class = "spicy_invalid_data"
  )
  expect_match(conditionMessage(err), "`mids` holds several", fixed = TRUE)
})

skip_pool <- function() {
  skip_on_cran()
  for (p in c("mice", "broom", "splines")) {
    skip_if_not_installed(p)
  }
}

expect_refused <- function(object, message, class = "spicy_invalid_input") {
  err <- expect_error(object, class = class)
  for (text in message) {
    expect_match(conditionMessage(err), text, fixed = TRUE)
  }
}

test_that("an object that cannot be pooled is refused by its reason", {
  skip_pool()
  sets <- pool_sets(3L)
  unsupported <- function(object, message) {
    expect_refused(object, message, "spicy_unsupported")
  }
  one <- mice::as.mira(list(lm(y ~ x, sets[[1L]])))
  unsupported(table_regression(one), "at least two imputed data sets")
  mixed <- mice::as.mira(list(
    lm(y ~ x, sets[[1L]]),
    glm(z ~ x, binomial, sets[[2L]])
  ))
  unsupported(table_regression(mixed), "several classes: `lm` and `glm`")
  nls_fits <- pool_fits(
    quote(stats::nls(y ~ a + b * x, start = list(a = 0, b = 1))),
    sets
  )
  unsupported(
    table_regression(nls_fits),
    c("`nls` fits on imputed data are not pooled yet", "Classes pooled: lm")
  )
  links <- mice::as.mira(list(
    glm(z ~ x, binomial, sets[[1L]]),
    glm(z ~ x, binomial("probit"), sets[[2L]])
  ))
  expect_refused(table_regression(links), "Their family or link differs")
})

test_that("a level that is not in every data set stops the table", {
  skip_pool()
  sets <- pool_sets(3L)
  gone <- sets
  gone[[2L]] <- droplevels(subset(gone[[2L]], g != "c"))
  gone[[3L]] <- gone[[2L]]
  expect_refused(
    table_regression(pool_fits(quote(lm(y ~ x + g)), gone)),
    "Level \"c\" of `g` is absent from imputed data sets 2 and 3."
  )
  # The reference level: the coefficients then compare other groups.
  ref <- sets
  ref[[3L]] <- droplevels(subset(ref[[3L]], g != "a"))
  expect_refused(
    table_regression(pool_fits(quote(lm(y ~ x + g)), ref)),
    "Level \"a\" of `g` is absent from imputed data set 3."
  )
  ref <- sets
  ref[[2L]]$g <- stats::relevel(ref[[2L]]$g, "b")
  expect_refused(
    table_regression(pool_fits(quote(lm(y ~ x + g)), ref)),
    "The reference level of `g` is not the same"
  )
  # The outcome of an ordinal model.
  skip_if_not_installed("MASS")
  sets <- lapply(sets, function(d) {
    transform(d, o4 = cut(y, c(-Inf, -1, 0, 1, Inf), labels = letters[1:4]))
  })
  sets[[2L]] <- droplevels(subset(sets[[2L]], o4 != "d"))
  expect_refused(
    table_regression(pool_fits(quote(MASS::polr(o4 ~ x, Hess = TRUE)), sets)),
    "Level \"d\" of the outcome `o4` is absent from imputed data set 2."
  )
})

# The first data set of three keeps the outcome `v`, the second has its
# levels in another order.
outcome_moved <- function(v, sets = pool_sets(3L)) {
  sets[[2L]][[v]] <- factor(sets[[2L]][[v]], rev(levels(sets[[2L]][[v]])))
  sets
}
# The last level of `o` without observations in the data sets `k`.
outcome_emptied <- function(k) {
  sets <- pool_sets(3L)
  for (i in k) {
    sets[[i]]$o[sets[[i]]$o == "high"] <- "mid"
  }
  sets
}
binary_sets <- function() {
  lapply(pool_sets(3L), transform, f = factor(z, 0:1, c("no", "yes")))
}
moved_outcome <- "Their order of the outcome levels differs."

test_that("polr fits with other outcome levels in a data set are refused", {
  skip_pool()
  skip_if_not_installed("MASS")
  cl <- quote(MASS::polr(o ~ x, Hess = TRUE))
  expect_refused(
    table_regression(pool_fits(cl, outcome_moved("o"))),
    moved_outcome
  )
  # The frame of a polr keeps the level that lost its observations.
  expect_refused(
    table_regression(pool_fits(cl, outcome_emptied(2L))),
    "Level \"high\" of the outcome `o` is absent from imputed data set 2."
  )
})

test_that("multinom fits with other outcome levels in a data set are refused", {
  skip_pool()
  skip_if_not_installed("nnet")
  cl <- quote(nnet::multinom(o ~ x, trace = FALSE))
  expect_refused(
    table_regression(pool_fits(cl, outcome_moved("o"))),
    moved_outcome
  )
  expect_warning(fits <- pool_fits(cl, outcome_emptied(2L)), "high")
  expect_refused(
    table_regression(fits),
    "Level \"high\" of the outcome `o` is absent from imputed data set 2."
  )
  # Without observations in any data set, it is one model again.
  expect_warning(
    expect_warning(
      expect_warning(fits <- pool_fits(cl, outcome_emptied(1:3)), "high"),
      "high"
    ),
    "high"
  )
  rows <- pool_rows(table_regression(fits))
  expect_equal(unique(rows$outcome_level), "mid")
  one <- vapply(fits$analyses, function(f) coef(f)[["x"]], 1)
  expect_equal(rows$estimate[grepl("x$", rows$term)], mean(one))
})

test_that("binomial glm fits with the outcome levels moved are refused", {
  skip_pool()
  cl <- quote(glm(f ~ x, family = binomial))
  expect_refused(
    table_regression(pool_fits(cl, outcome_moved("f", binary_sets()))),
    moved_outcome
  )
  # The same levels everywhere: the numbers of the 0/1 outcome.
  rows <- pool_rows(table_regression(pool_fits(cl, binary_sets())))
  ref <- pool_rows(table_regression(
    pool_fits(quote(glm(z ~ x, family = binomial)), binary_sets())
  ))
  expect_equal(nrow(rows), 2L)
  expect_equal(rows$estimate, ref$estimate)
  expect_equal(rows$std.error, ref$std.error)
})

test_that("lm fits of a factor on imputed data are refused, as one alone", {
  skip_pool()
  fits <- suppressWarnings(pool_fits(quote(lm(f ~ x)), binary_sets()))
  msg <- function(m) {
    conditionMessage(expect_error(
      table_regression(m),
      "The response of this `lm` model is a factor.",
      class = "spicy_unsupported"
    ))
  }
  expect_equal(msg(fits), msg(fits$analyses[[1L]]))
  # Said before the order of the levels, which is no way out.
  moved <- outcome_moved("f", binary_sets())
  moved <- suppressWarnings(pool_fits(quote(lm(f ~ x)), moved))
  expect_equal(msg(moved), msg(fits))
})

test_that("binomial glmer fits with the outcome levels moved are refused", {
  skip_pool()
  skip_if_not_installed("lme4")
  cl <- quote(lme4::glmer(f ~ x + (1 | g), family = binomial))
  expect_refused(
    table_regression(pool_fits(cl, outcome_moved("f", binary_sets()))),
    moved_outcome
  )
})

test_that("a coefficient that some data sets lack stops the table", {
  skip_pool()
  sets <- lapply(pool_sets(3L), function(d) transform(d, x2 = w))
  sets[[3L]]$x2 <- 2 * sets[[3L]]$x
  expect_refused(
    table_regression(pool_fits(quote(lm(y ~ x + x2)), sets)),
    "`x2` cannot be estimated in imputed data set 3."
  )
  # Another formula altogether.
  fits <- mice::as.mira(list(
    lm(y ~ x + w, sets[[1L]]),
    lm(y ~ x, sets[[2L]])
  ))
  expect_refused(
    table_regression(fits),
    "Their formula differs"
  )
  # A variable that is a number here and a factor there.
  sets[[2L]]$w <- factor(round(sets[[2L]]$w))
  expect_refused(
    table_regression(pool_fits(quote(lm(y ~ x + w)), sets)),
    "`w` has no estimate in imputed data set 2."
  )
})

test_that("a basis computed from the data is refused when it moves", {
  skip_pool()
  sets <- pool_sets(3L)
  moving <- list(
    "poly(x, 2)" = quote(lm(y ~ poly(x, 2) + g)),
    "scale(x)" = quote(lm(y ~ scale(x))),
    "splines::ns(x, 3)" = quote(glm(z ~ splines::ns(x, 3), family = binomial)),
    "splines::bs(x, 4)" = quote(lm(y ~ w + splines::bs(x, 4)))
  )
  for (term in names(moving)) {
    expect_refused(
      table_regression(pool_fits(moving[[term]], sets)),
      c(
        sprintf("The columns of `%s` are not the same", term),
        "poly(x, 2, raw = TRUE)"
      )
    )
  }
  # The same basis in every data set: `w` is complete, or the basis fixed.
  still <- list(
    quote(lm(y ~ poly(w, 2) + x)),
    quote(lm(y ~ poly(x, 2, raw = TRUE))),
    quote(lm(
      y ~ splines::ns(x, knots = 0, Boundary.knots = c(-2, 2))
    )),
    quote(lm(y ~ scale(x, center = 1, scale = 2)))
  )
  for (call in still) {
    fits <- pool_fits(call, sets)
    expect_equal(
      pool_rows(table_regression(fits))$estimate,
      unname(rowMeans(vapply(fits$analyses, coef, coef(fits$analyses[[1L]]))))
    )
  }
})

test_that("a term computed from an imputed variable is refused by its values", {
  skip_pool()
  sets <- pool_sets(3L)
  moving <- list(
    "I(x - mean(x))" = quote(lm(y ~ I(x - mean(x)) + g)),
    "I(x/sd(x))" = quote(glm(z ~ w + I(x / sd(x)), family = binomial)),
    "I(x > median(x))" = quote(lm(y ~ I(x > median(x)))),
    "I(w * (x - min(x)))" = quote(lm(y ~ I(w * (x - min(x))))),
    "cut(x, 3)" = quote(lm(y ~ cut(x, 3)))
  )
  for (term in names(moving)) {
    expect_refused(
      table_regression(pool_fits(moving[[term]], sets)),
      c(
        sprintf("The columns of `%s` are not the same", term),
        "a number in place of `mean(x)`"
      )
    )
  }
  # With `data` in the call of the fits, and in a mixed model.
  fits <- mice::as.mira(lapply(sets, function(d) lm(y ~ I(x - mean(x)), d)))
  expect_refused(table_regression(fits), "`I(x - mean(x))` are not the same")
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- pool_fits(quote(lme4::lmer(y ~ I(x - mean(x)) + (1 | id))), sets)
    expect_refused(table_regression(fits), "`I(x - mean(x))` are not the same")
  }
  # A term that reads the row alone, constants kept outside included, or
  # one computed from a complete variable.
  m <- 0.5
  k <- c(-1, 1)
  still <- list(
    quote(lm(y ~ x + I(x^2))),
    quote(lm(y ~ log(x + 10))),
    quote(lm(y ~ I(x > 0.3))),
    quote(lm(y ~ I(x - 50))),
    quote(lm(y ~ I(x * w))),
    quote(lm(y ~ I(w - mean(w)) + x)),
    quote(lm(y ~ factor(g) + cut(x, c(-Inf, 0, Inf)))),
    bquote(lm(y ~ I(x - .(m)) + I(x > .(k[1L]))))
  )
  for (call in still) {
    fits <- pool_fits(call, sets)
    expect_equal(
      pool_rows(table_regression(fits))$estimate,
      unname(rowMeans(vapply(fits$analyses, coef, coef(fits$analyses[[1L]]))))
    )
  }
  fits <- mice::as.mira(lapply(sets, function(d) lm(y ~ I(x - m), d)))
  expect_no_error(table_regression(fits))
  # A column kept outside the data is not cut with its rows: not asked.
  v <- sets[[1L]]$w
  fits <- mice::as.mira(lapply(sets, function(d) lm(y ~ I(x - v), d)))
  expect_no_error(table_regression(fits))
  # Data that are gone: the terms are not computed.
  gone <- sets
  fits <- mice::as.mira(lapply(1:3, function(k) {
    f <- lm(y ~ I(x - mean(x)), gone[[k]])
    f$call$data <- quote(nowhere)
    f
  }))
  expect_no_error(table_regression(fits))
})

test_that("what is not pooled is refused, in one table and in a stack", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(lm(y ~ x + g)), sets)
  unsupported <- function(message, models = fits, ...) {
    expect_refused(table_regression(models, ...), message, "spicy_unsupported")
  }

  unsupported("`ci_method = \"profile\"` is not", ci_method = "profile")
  unsupported("`re_test = \"lrt\"` is not", re_test = "lrt")
  unsupported("`re_ci = \"profile\"` is not", re_ci = "profile")
  unsupported("`vcov = \"bootstrap\"` is not", vcov = "bootstrap")
  unsupported(
    "`vcov = \"jackknife\"` is not",
    list(fits, lm(y ~ x, sets[[1L]])),
    vcov = list("jackknife", "HC3")
  )
  unsupported(
    "`\"n_events\"` in `show_columns`",
    show_columns = c("b", "n_events")
  )
  unsupported(
    "`\"partial_eta2\"` in `show_columns`",
    show_columns = c("b", "partial_eta2")
  )
  unsupported(
    c("Tokens `\"aic\"` and `\"sigma\"` in", "No accepted rule"),
    show_fit_stats = c("nobs", "aic", "sigma")
  )
  unsupported(
    "`re_test = \"lrt\"` is not",
    re_test = "lrt",
    layout = "stacked"
  )

  # Beside an ordinary model the statistic stays, blank for the pooled one.
  one <- lm(y ~ x, sets[[1L]])
  tab <- table_regression(
    list(fits, one),
    show_fit_stats = c("nobs", "aic"),
    vcov = list("HC3", "bootstrap"),
    boot_n = 50L
  )
  expect_equal(broom::glance(tab)$AIC, c(NA, stats::AIC(one)))
})

test_that("models passed without list() have the error of a forgotten list()", {
  skip_on_cran()
  skip_if_not_installed("mice")
  imp <- pool_data()
  small <- with(imp, lm(chl ~ bmi))
  large <- with(imp, lm(chl ~ bmi + age))
  err <- expect_error(
    table_regression(small, large),
    class = "spicy_invalid_input"
  )
  expect_match(
    conditionMessage(err),
    "table_regression(list(m1, m2))",
    fixed = TRUE
  )
})
