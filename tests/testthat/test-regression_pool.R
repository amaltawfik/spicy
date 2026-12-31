# The table of a model fitted on imputed data sets (R/regression_pool.R):
# the pooled numbers against mice::pool(), and what the note says.

skip_pool <- function() {
  skip_on_cran()
  for (p in c(
    "mice",
    "broom",
    "MASS",
    "ordinal",
    "nnet",
    "survival",
    "mclogit"
  )) {
    skip_if_not_installed(p)
  }
}

# The rows of mice::pool(), under the names of tidy().
mice_rows <- function(fit) {
  # broom warns, once per session, that it reads an mblogit as an lm.
  p <- suppressWarnings(mice::pool(fit)$pooled)
  p$term <- sub("~", ": ", as.character(p$term), fixed = TRUE)
  if (!is.null(p$y.level)) {
    p$term <- paste0(p$y.level, ": ", p$term)
  }
  p
}

# The variance and the df of the rows `ref` of mice::pool() for the fits of a
# polr, from the variance the table reads.
pooled_as_read <- function(fit, ref) {
  one <- function(k) {
    each <- vapply(
      fit$analyses,
      function(f) c(c(stats::coef(f), f$zeta)[[k]], .fit_vcov(f)[k, k]),
      double(2)
    )
    n <- ref$dfcom[1L] + 1
    unlist(mice::pool.scalar(each[1L, ], each[2L, ], n = n)[c("t", "df")])
  }
  as.data.frame(t(vapply(ref$term, one, double(2))))
}

test_that("every pooled class matches mice::pool()", {
  skip_pool()
  calls <- pool_calls()
  sets <- pool_sets()
  for (cl in names(calls)) {
    fit <- pool_fits(calls[[cl]], sets)
    ref <- mice_rows(fit)
    # The complete-data df mice takes for every class are the residual df,
    # those of a Cox model its events less its coefficients; spicy tests
    # some classes on the normal distribution, `df` sets the df of mice. An
    # mblogit takes them as a number.
    got <- pool_rows(table_regression(
      fit,
      df = if (cl %in% c("coxph", "mblogit")) ref$dfcom[1L] else "residual"
    ))
    ref <- ref[match(got$term, ref$term), ]
    if (cl == "polr") {
      # mice reads the variance of a polr in the numerical Hessian of MASS,
      # 4e-8 from the one the table reads (Windows, 2026-12-31).
      expect_equal(got$std.error, sqrt(ref$t), tolerance = 1e-3)
      ref[c("t", "df")] <- pooled_as_read(fit, ref)
    }
    expect_equal(got$estimate, ref$estimate, tolerance = 1e-10, info = cl)
    expect_equal(got$std.error, sqrt(ref$t), tolerance = 1e-10, info = cl)
    expect_equal(got$df, ref$df, tolerance = 1e-8, info = cl)
    expect_equal(
      got$p.value,
      2 * stats::pt(-abs(ref$estimate / sqrt(ref$t)), ref$df),
      tolerance = 1e-8,
      info = cl
    )
    half <- stats::qt(0.975, ref$df) * sqrt(ref$t)
    expect_equal(got$conf.low, ref$estimate - half, tolerance = 1e-8, info = cl)
    expect_equal(
      got$conf.high,
      ref$estimate + half,
      tolerance = 1e-8,
      info = cl
    )
  }
})

test_that("a class tested on z takes the df of Rubin (1987)", {
  skip_pool()
  fit <- pool_fits(pool_calls()$glm)
  tab <- table_regression(fit)
  got <- pool_rows(tab)
  ref <- mice_rows(fit)
  ref <- ref[match(got$term, ref$term), ]
  expect_equal(got$df, 4 / ref$lambda^2, tolerance = 1e-8)
  expect_match(
    attr(tab, "note"),
    "t distribution with Rubin's df",
    fixed = TRUE
  )
  or <- pool_rows(table_regression(fit, exponentiate = TRUE))
  expect_equal(or$estimate, exp(got$estimate))
  expect_equal(or$conf.low, exp(got$conf.low))
  expect_equal(or$p.value, got$p.value)
})

test_that("without missing information the table is the ordinary one", {
  skip_pool()
  d <- pool_sets(1L)[[1L]]
  same <- rep(list(d), 3L)
  calls <- pool_calls()
  for (cl in names(calls)) {
    one <- eval(calls[[cl]], d, globalenv())
    a <- table_regression(pool_fits(calls[[cl]], same), show_fit_stats = "nobs")
    b <- table_regression(one, show_fit_stats = "nobs")
    # The note names the pooling; every cell is the same.
    expect_equal(
      as.data.frame(a),
      as.data.frame(b),
      ignore_attr = TRUE,
      info = cl
    )
    ta <- as.data.frame(broom::tidy(a))
    tb <- as.data.frame(broom::tidy(b))
    expect_equal(ta[names(tb)], tb, info = cl)
  }
})

test_that("nothing the table prints is that of the first data set", {
  skip_pool()
  sets <- pool_sets()
  other <- sets
  for (k in 2:5) {
    # Another draw in the other data sets, and one row fewer.
    other[[k]]$x <- other[[k]]$x * 1.3 + stats::rnorm(1L)
    other[[k]]$g <- rev(other[[k]]$g)
    other[[k]]$x[1:8] <- NA
  }
  calls <- pool_calls()
  num <- c("estimate", "std.error", "conf.low", "conf.high", "statistic")
  num <- c(num, "df", "p.value")
  for (cl in names(calls)) {
    a <- table_regression(pool_fits(calls[[cl]], sets))
    expect_warning(
      b <- table_regression(pool_fits(calls[[cl]], other)),
      class = "spicy_caveat"
    )
    ra <- pool_rows(a)
    rb <- pool_rows(b)
    moved <- as.matrix(ra[num]) != as.matrix(rb[num])
    expect_true(all(moved), info = cl)
    ga <- unlist(Filter(is.numeric, as.data.frame(broom::glance(a))))
    gb <- unlist(Filter(is.numeric, as.data.frame(broom::glance(b))))
    # The number of data sets is the same.
    shown <- !is.na(ga) & names(ga) != "nimp"
    # The events of a Cox model differ too: shown when they do not vary.
    expect_true(all(is.na(gb[shown]) | ga[shown] != gb[shown]), info = cl)
  }
})

test_that("the note says what differs between the data sets", {
  skip_pool()
  sets <- pool_sets(3L)
  expect_match(
    attr(table_regression(pool_fits(quote(lm(y ~ x)), sets)), "note"),
    "Estimates pooled over 3 imputed data sets (Rubin's rules).",
    fixed = TRUE
  )
  # Rows missing in every data set, the same number.
  gone <- lapply(sets, function(d) replace(d, "x", list(replace(d$x, 1:5, NA))))
  tab <- table_regression(pool_fits(quote(lm(y ~ x)), gone))
  expect_match(
    attr(tab, "note"),
    "Rows with missing values removed: 5.",
    fixed = TRUE
  )
  gone[[2L]]$x[1:9] <- NA
  expect_warning(
    tab <- table_regression(pool_fits(quote(lm(y ~ x)), gone)),
    "231 to 235",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_equal(broom::glance(tab)$nobs, 231)
  expect_match(attr(tab, "note"), "imputed data sets (231", fixed = TRUE)
  expect_no_match(attr(tab, "note"), "removed", fixed = TRUE)

  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(pool_fits(quote(lm(y ~ x)), sets)), "note"),
    "Estimations combin\u00E9es sur 3 jeux de donn\u00E9es imput\u00E9s",
    fixed = TRUE
  )
})

test_that("a warning of the fits is given once, with its number of data sets", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- lapply(sets, function(d) {
    stats::glm(z ~ x, stats::binomial, d)
  })
  fits[[2L]]$converged <- FALSE
  w <- capture_warnings(tab <- table_regression(mice::as.mira(fits)))
  expect_length(w, 1L)
  expect_match(w, "convergence problem", fixed = TRUE)
  expect_match(w, "In 1 of 3 imputed data sets", fixed = TRUE)
  expect_match(
    attr(tab, "note"),
    "The model did not converge in 1 of the 3 imputed data sets.",
    fixed = TRUE
  )
  for (k in 1:3) {
    fits[[k]]$converged <- FALSE
  }
  w <- capture_warnings(table_regression(mice::as.mira(fits)))
  expect_length(w, 1L)
  expect_no_match(w, "imputed data sets", fixed = TRUE)
})

test_that("a coefficient no data set estimates keeps the ordinary note", {
  skip_pool()
  sets <- lapply(pool_sets(3L), function(d) transform(d, x2 = 2 * x))
  tab <- table_regression(pool_fits(quote(lm(y ~ x + x2)), sets))
  one <- table_regression(lm(y ~ x + x2, sets[[1L]]))
  expect_match(attr(one, "note"), "Rank-deficient model", fixed = TRUE)
  expect_match(attr(tab, "note"), "Rank-deficient model", fixed = TRUE)
})

test_that("a mitml.result and a list of models are pooled too", {
  skip_pool()
  skip_if_not_installed("mitml")
  sets <- pool_sets(3L)
  mira <- pool_fits(quote(lm(y ~ x + g)), sets)
  mitml <- with(mitml::as.mitml.list(sets), lm(y ~ x + g))
  expect_equal(
    pool_rows(table_regression(mitml)),
    pool_rows(table_regression(mira))
  )
  one <- lm(y ~ x, sets[[1L]])
  for (lay in c("columns", "stacked")) {
    tab <- table_regression(list(Pooled = mira, One = one), layout = lay)
    got <- pool_rows(tab)
    expect_equal(
      got$estimate[got$model_id == "Pooled"],
      pool_rows(table_regression(mira))$estimate,
      info = lay
    )
    expect_equal(
      got$std.error[got$model_id == "One"],
      unname(sqrt(diag(vcov(one)))),
      info = lay
    )
    expect_match(attr(tab, "note"), "3 imputed data sets", fixed = TRUE)
  }
})

test_that("the fraction of missing information has a column and its tidiers", {
  skip_pool()
  sets <- pool_sets()
  fits <- pool_fits(quote(glm(z ~ x + g, family = binomial)), sets)
  tab <- table_regression(fits, show_columns = c("b", "fmi"))
  td <- pool_rows(tab)
  p <- mice::pool(fits)$pooled
  p <- p[match(td$term, p$term), ]
  expect_equal(td$riv, p$riv, tolerance = 1e-10)
  expect_equal(td$lambda, p$lambda, tolerance = 1e-10)
  # Rubin (1987), the limit of Barnard and Rubin (1999) for a z test.
  expect_equal(
    td$fmi,
    (td$riv + 2 / (td$df + 3)) / (td$riv + 1),
    tolerance = 1e-10
  )
  expect_equal(broom::glance(tab)$nimp, 5L)
  expect_match(
    attr(tab, "note"),
    "fraction of missing information",
    fixed = TRUE
  )
  df <- as.data.frame(tab)
  expect_true("FMI" %in% names(df))
  expect_equal(df$FMI[1:2], td$fmi[1:2])
  expect_match(
    paste(utils::capture.output(print(tab)), collapse = "\n"),
    formatC(td$fmi[2L], format = "f", digits = 2),
    fixed = TRUE
  )

  # Finite complete-data df, and no missing information at all.
  one <- pool_fits(quote(lm(y ~ x)), rep(sets[1L], 3L))
  none <- pool_rows(table_regression(one))
  expect_equal(none$fmi, c(0, 0), tolerance = 1e-10)
  lin <- pool_rows(table_regression(pool_fits(quote(lm(y ~ x)), sets)))
  l <- function(u) (u + 1) / (u + 3)
  expect_equal(lin$fmi, 1 - l(lin$df) / l(238) * (1 - lin$lambda))

  # The cut-points, and a model without the column beside a pooled one.
  polr <- pool_fits(quote(MASS::polr(o ~ x, Hess = TRUE)), sets)
  cuts <- table_regression(polr, show_columns = c("b", "fmi"))
  expect_false(anyNA(pool_rows(cuts)$fmi))
  plain <- lm(y ~ x, sets[[1L]])
  for (lay in c("columns", "stacked")) {
    two <- table_regression(
      list(a = fits, b = plain),
      show_columns = c("b", "fmi"),
      layout = lay
    )
    rows <- pool_rows(two)
    expect_true(all(is.na(rows$fmi[rows$model_id == "b"])), info = lay)
    expect_false(anyNA(rows$fmi[rows$model_id == "a"]), info = lay)
  }
  long <- table_regression(fits, output = "long")
  expect_true(all(c("riv", "lambda", "fmi") %in% names(long)))

  # An ordinary table has none of it.
  expect_false("fmi" %in% names(broom::tidy(table_regression(plain))))
  expect_false("nimp" %in% names(broom::glance(table_regression(plain))))
  expect_error(
    table_regression(plain, show_columns = c("b", "fmi")),
    "needs a model fitted on imputed data",
    class = "spicy_invalid_input"
  )
})

test_that("lm fits without residual df keep their coefficients, as one alone", {
  skip_pool()
  # As many coefficients as observations: an estimate without a variance.
  sets <- lapply(c(0, 0.1, 0.5), function(k) {
    data.frame(y = c(1, 3, 2 + k, 5 + 3 * k), g = factor(letters[1:4]))
  })
  fits <- pool_fits(quote(lm(y ~ g)), sets)
  tab <- table_regression(fits)
  rows <- pool_rows(tab)
  expect_equal(rows$term, c("(Intercept)", "gb", "gc", "gd"))
  expect_equal(rows$estimate, c(1, 2, 1.2, 4.6))
  expect_true(all(is.na(rows$std.error)))
  one <- table_regression(fits$analyses[[1L]])
  expect_equal(names(as.data.frame(tab)), names(as.data.frame(one)))
  expect_no_match(attr(tab, "note"), "Rank-deficient")
})

test_that("a row without a standard error in some data sets only is empty", {
  skip_on_cran()
  row <- function(se) {
    data.frame(estimate = c(1, 2), std_error = se, df = Inf, test_type = "z")
  }
  out <- .mi_pool_rows(list(row(c(NA, NA)), row(c(1, NA))), 0.95)
  expect_equal(out$estimate, c(NA, 2))
  expect_true(all(is.na(out$std_error)))
  expect_true(all(is.na(out$p_value)))
})
