# `nested = TRUE` over models fitted on imputed data sets
# (R/regression_pool.R): the D1 test of the coefficients a model adds.

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", ...)) {
    skip_if_not_installed(p)
  }
}

# The row of glance() of the second model of a nested pair.
change <- function(small, large, ...) {
  tab <- table_regression(list(small, large), nested = TRUE, ...)
  as.data.frame(broom::glance(tab))[2L, ]
}

test_that("the change test of an lm is the D1 of mice and mitml", {
  skip_pool("mitml")
  sets <- pool_sets()
  a <- pool_fits(quote(lm(y ~ x)), sets)
  b <- pool_fits(quote(lm(y ~ x + g)), sets)
  got <- change(a, b)
  ref <- mice::D1(b, a)$result
  expect_equal(got$F.change, ref[[1L, "F.value"]], tolerance = 1e-8)
  expect_equal(got$df1.change, ref[[1L, "df1"]])
  expect_equal(got$df2.change, ref[[1L, "df2"]], tolerance = 1e-8)
  expect_equal(got$p.value.change, ref[[1L, "P(>F)"]], tolerance = 1e-8)
  tst <- mitml::testModels(
    b$analyses,
    a$analyses,
    method = "D1",
    df.com = stats::df.residual(b$analyses[[1L]])
  )$test
  expect_equal(got$F.change, tst[[1L, "F.value"]], tolerance = 1e-8)
  expect_equal(got$df2.change, tst[[1L, "df2"]], tolerance = 1e-8)
  # The changes of R-squared are those of the pooled ones.
  g <- broom::glance(table_regression(list(a, b)))
  expect_equal(got$r.squared.change, diff(g$r.squared))
  expect_equal(got$adj.r.squared.change, diff(g$adj.r.squared))
  expect_equal(
    got$f2.change,
    diff(g$r.squared) / (1 - g$r.squared[2L])
  )
  # `df` sets the test of the coefficients, not the partial F of an lm.
  expect_equal(change(a, b, df = Inf)$df2.change, got$df2.change)
})

test_that("the change test of the other classes is their pooled Wald test", {
  skip_pool("mitml", "MASS", "survival", "lme4", "nnet")
  sets <- pool_sets()
  pairs <- list(
    list(
      quote(glm(z ~ x, family = binomial)),
      quote(glm(z ~ x + g, family = binomial))
    ),
    list(
      quote(survival::coxph(survival::Surv(time, event) ~ x)),
      quote(survival::coxph(survival::Surv(time, event) ~ x + g))
    ),
    list(
      quote(MASS::polr(o ~ x, Hess = TRUE)),
      quote(MASS::polr(o ~ x + g, Hess = TRUE))
    ),
    list(
      quote(lme4::lmer(y ~ x + (1 | id))),
      quote(lme4::lmer(y ~ x + g + (1 | id)))
    )
  )
  for (p in pairs) {
    a <- pool_fits(p[[1L]], sets)
    b <- pool_fits(p[[2L]], sets)
    got <- change(a, b)
    # Infinite complete-data df: the df of Li, Raghunathan and Rubin.
    ref <- mitml::testModels(b$analyses, a$analyses, method = "D1")$test
    info <- deparse1(p[[2L]])
    # mitml reads the variance of a polr in the numerical Hessian of MASS.
    polr <- grepl("polr", info, fixed = TRUE)
    tol <- if (polr) 1e-3 else 1e-8
    expect_equal(got$wald.F.change, ref[[1L, "F.value"]], tolerance = tol)
    expect_equal(got$wald.df1.change, 2, info = info)
    expect_equal(got$wald.df2.change, ref[[1L, "df2"]], tolerance = tol)
    if (polr) {
      expect_lt(abs(got$p.value.change - ref[[1L, "P(>F)"]]), 1e-3)
    } else {
      expect_equal(got$p.value.change, ref[[1L, "P(>F)"]], tolerance = 1e-8)
    }
    expect_true(is.na(got$chisq.change %||% NA))
    expect_true(is.na(got$AIC.change %||% NA))
  }
  # With the residual df, the test of mice.
  a <- pool_fits(pairs[[1L]][[1L]], sets)
  b <- pool_fits(pairs[[1L]][[2L]], sets)
  got <- change(a, b, df = "residual")
  ref <- mice::D1(b, a)$result
  expect_equal(got$wald.F.change, ref[[1L, "F.value"]], tolerance = 1e-8)
  expect_equal(got$wald.df2.change, ref[[1L, "df2"]], tolerance = 1e-8)
  # A multinomial model: the coefficients of every equation.
  calls <- pool_calls()
  small <- quote(nnet::multinom(o ~ x, trace = FALSE, reltol = 1e-12))
  b <- pool_fits(calls$multinom, sets)
  got <- change(pool_fits(small, sets), b)
  expect_equal(got$wald.df1.change, 4)
  q <- vapply(b$analyses, function(f) c(coef(f)[, 3:4]), numeric(4))
  on <- c("mid:gb", "high:gb", "mid:gc", "high:gc")
  V <- Reduce(`+`, lapply(b$analyses, function(f) vcov(f)[on, on])) / 5
  r <- 1.2 * sum(diag(stats::cov(t(q)) %*% solve(V))) / 4
  est <- rowMeans(q)
  expect_equal(
    got$wald.F.change,
    drop(est %*% solve(V, est)) / (4 * (1 + r)),
    tolerance = 1e-8
  )
  # The same model by mblogit(): another optimizer.
  skip_if_not_installed("mclogit")
  small <- quote(mclogit::mblogit(o ~ x, trace = FALSE))
  mb <- change(pool_fits(small, sets), pool_fits(calls$mblogit, sets))
  expect_equal(mb$wald.df1.change, 4)
  expect_equal(mb$wald.F.change, got$wald.F.change, tolerance = 1e-3)
})

test_that("data sets that agree give the ordinary change test", {
  skip_pool("sandwich")
  d <- pool_sets(1L)[[1L]]
  same <- rep(list(d), 3L)
  ordinary <- function(cl) eval(cl, d, globalenv())
  small <- quote(lm(y ~ x))
  large <- quote(lm(y ~ x + g))
  for (v in c("classical", "HC3")) {
    got <- change(pool_fits(small, same), pool_fits(large, same), vcov = v)
    ref <- change(ordinary(small), ordinary(large), vcov = v)
    test <- if (v == "HC3") {
      c("wald.F.change", "wald.df1.change", "wald.df2.change")
    } else {
      c("F.change", "df1.change", "df2.change")
    }
    cols <- c(test, "p.value.change", "r.squared.change")
    expect_equal(got[cols], ref[cols], tolerance = 1e-8, info = v)
    expect_false(anyNA(got[cols]))
  }
  # z tests: the Wald chi-square of the robust ordinary table.
  small <- quote(glm(z ~ x, family = binomial))
  large <- quote(glm(z ~ x + g, family = binomial))
  got <- change(pool_fits(small, same), pool_fits(large, same), vcov = "HC0")
  ref <- change(ordinary(small), ordinary(large), vcov = "HC0")
  cols <- c("wald.chisq.change", "wald.df1.change", "p.value.change")
  expect_equal(got[cols], ref[cols], tolerance = 1e-8)
  expect_false(anyNA(got[cols]))
})

test_that("one added coefficient has the test of that coefficient", {
  skip_pool("clubSandwich")
  sets <- pool_sets()
  a <- pool_fits(quote(lm(y ~ x)), sets)
  b <- pool_fits(quote(lm(y ~ x + w)), sets)
  got <- change(a, b)
  row <- pool_rows(table_regression(b))
  row <- row[row$term == "w", ]
  expect_equal(got$F.change, row$statistic^2, tolerance = 1e-8)
  expect_equal(got$df2.change, row$df, tolerance = 1e-8)
  expect_equal(got$p.value.change, row$p.value, tolerance = 1e-8)
  # mice gives such a test m - 1 df.
  expect_equal(mice::D1(b, a)$result[[1L, "df2"]], 4)
  # Satterthwaite df, one per coefficient: that of the added one, and no
  # test for a block of several.
  got <- change(a, b, vcov = "CR2", cluster = ~id)
  row <- pool_rows(table_regression(b, vcov = "CR2", cluster = ~id))
  row <- row[row$term == "w", ]
  expect_equal(got$wald.df2.change, row$df, tolerance = 1e-8)
  expect_equal(got$p.value.change, row$p.value, tolerance = 1e-8)
  b <- pool_fits(quote(lm(y ~ x + g)), sets)
  expect_warning(
    got <- change(a, b, vcov = "CR2", cluster = ~id),
    "needs one number of complete-data df",
    class = "spicy_undefined_stat"
  )
  expect_false(is.na(got$r.squared.change))
  expect_true(is.na(got$p.value.change %||% NA))
  got <- change(a, b, vcov = "CR2", cluster = ~id, df = "clusters")
  expect_true(is.finite(got$p.value.change))
})

test_that("a pair that is not nested has no test, with its reason", {
  skip_pool("lme4", "survival")
  sets <- pool_sets(3L)

  refuse <- function(a, b, why) {
    err <- expect_error(
      table_regression(
        list(a, b),
        nested = TRUE,
        show_fit_stats = c("nobs", "p_change")
      ),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), why, fixed = TRUE)
  }
  a <- pool_fits(quote(lm(y ~ x)), sets)
  b <- pool_fits(quote(lm(y ~ x + g)), sets)
  refuse(a, lm(y ~ x + g, sets[[1L]]), "fitted on imputed data, and not")
  refuse(
    a,
    pool_fits(quote(lm(y ~ x + g)), pool_sets(4L)),
    "fitted on 3 and 4 imputed data sets"
  )
  refuse(
    pool_fits(quote(glm(z ~ x, family = binomial)), sets),
    pool_fits(quote(glm(z ~ x + g, family = binomial("probit"))), sets),
    "differ by their class, family or link"
  )
  refuse(
    pool_fits(quote(lme4::lmer(y ~ x + (1 | id))), sets),
    pool_fits(quote(lme4::lmer(y ~ x + g + (0 + w | id))), sets),
    "differ by their random effects"
  )
  refuse(
    pool_fits(
      quote(survival::coxph(survival::Surv(time, event) ~ x)),
      sets
    ),
    pool_fits(
      quote(survival::coxph(
        survival::Surv(time, event) ~ x + w + strata(g2)
      )),
      lapply(sets, function(d) transform(d, g2 = w > 0.5))
    ),
    "differ by their strata"
  )
  refuse(
    a,
    pool_fits(quote(lm(y ~ x + g + offset(w))), sets),
    "differ by their offset"
  )
  # Other imputations of the same variable, in the last data set only.
  moved <- sets
  moved[[3L]]$x <- rev(moved[[3L]]$x)
  refuse(
    a,
    pool_fits(quote(lm(y ~ x + g)), moved),
    "the values of `x` differ"
  )
  w <- capture_warnings(
    err <- expect_error(
      table_regression(
        list(a, pool_fits(quote(lm(y ~ I(2 * x) + g)), sets)),
        nested = TRUE,
        show_fit_stats = "f_change"
      ),
      "lacks the coefficient(s) `x`",
      fixed = TRUE
    )
  )
  expect_length(w, 1L)
  # In a default table the pair is empty, and the warning says why.
  expect_warning(
    tab <- table_regression(
      list(a, pool_fits(quote(lm(y ~ x + g)), moved)),
      nested = TRUE
    ),
    "the values of `x` differ",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_no_match(attr(tab, "note"), "Change test", fixed = TRUE)
})

test_that("a test that cannot be computed is left out, with its reason", {
  skip_pool("clubSandwich")
  sets <- lapply(pool_sets(3L), function(d) {
    transform(
      d,
      big = factor(as.integer(id) %% 3L),
      site = factor(id %in% 1:12)
    )
  })
  a <- pool_fits(quote(lm(y ~ x)), sets)
  b <- pool_fits(quote(lm(y ~ x + g + w)), sets)
  expect_warning(
    change(a, b, vcov = "CR1S", cluster = ~site),
    "singular",
    class = "spicy_undefined_stat"
  )
  few <- lapply(sets, function(d) d[1:8, ])
  expect_warning(
    got <- change(
      pool_fits(quote(lm(y ~ w)), few),
      pool_fits(quote(lm(y ~ w + x + time + count)), few)
    ),
    "too few",
    class = "spicy_undefined_stat"
  )
  expect_true(is.na(got$F.change %||% NA))
})

test_that("the changes of a likelihood are refused, with the test there is", {
  skip_pool()
  sets <- pool_sets(3L)
  a <- pool_fits(quote(lm(y ~ x)), sets)
  b <- pool_fits(quote(lm(y ~ x + g)), sets)
  for (tk in c("aic_change", "bic_change", "deviance_change")) {
    err <- expect_error(
      table_regression(list(a, b), nested = TRUE, show_fit_stats = tk),
      class = "spicy_unsupported"
    )
    expect_match(
      conditionMessage(err),
      "the pooled Wald test of the added coefficients",
      fixed = TRUE
    )
  }
  # A request for the likelihood ratio of a glm shows the Wald row.
  a <- pool_fits(quote(glm(z ~ x, family = binomial)), sets)
  b <- pool_fits(quote(glm(z ~ x + g, family = binomial)), sets)
  tab <- table_regression(
    list(a, b),
    nested = TRUE,
    show_fit_stats = c("nobs", "lrt_change", "p_change")
  )
  expect_true("wald_f_change" %in% as.data.frame(tab)[[1L]])
})

test_that("the note names the change test, and a stack compares its panels", {
  skip_pool("lme4")
  sets <- pool_sets(3L)
  fits <- list(
    pool_fits(quote(lme4::lmer(y ~ x + (1 | id))), sets),
    pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id))), sets)
  )
  tab <- table_regression(fits, nested = TRUE)
  expect_match(
    attr(tab, "note"),
    "Change test: D1 Wald test of the added coefficients over the imputed data sets.",
    fixed = TRUE
  )
  expect_no_match(attr(tab, "note"), "refits", fixed = TRUE)
  fits <- list(
    pool_fits(quote(lm(y ~ w)), sets),
    pool_fits(quote(lm(y ~ w + g)), sets),
    pool_fits(quote(lm(y ~ w + g + x)), sets)
  )
  wide <- as.data.frame(broom::glance(table_regression(fits, nested = TRUE)))
  stack <- table_regression(fits, nested = TRUE, layout = "stacked")
  long <- as.data.frame(broom::glance(stack))
  cols <- c("F.change", "df2.change", "p.value.change", "r.squared.change")
  expect_equal(long[cols], wide[cols], ignore_attr = TRUE)
  expect_false(anyNA(wide[2:3, cols]))
  expect_match(attr(stack, "note"), "D1 Wald test of the added", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(
    attr(table_regression(fits, nested = TRUE), "note"),
    "test de Wald D1 des coefficients ajout\u00E9s",
    fixed = TRUE
  )
})

test_that("every change statistic comes from all the data sets", {
  skip_pool("mitml")
  sets <- pool_sets()
  other <- sets
  for (k in 2:5) {
    other[[k]]$x <- other[[k]]$x * 1.3 + other[[k]]$w
    other[[k]]$g <- rev(other[[k]]$g)
  }
  small <- quote(lm(y ~ x))
  large <- quote(lm(y ~ x + g))
  a <- change(pool_fits(small, sets), pool_fits(large, sets))
  b <- change(pool_fits(small, other), pool_fits(large, other))
  cols <- c("F.change", "df2.change", "p.value.change")
  cols <- c(cols, "r.squared.change", "adj.r.squared.change", "f2.change")
  expect_true(all(unlist(a[cols]) != unlist(b[cols])))
  mitml <- function(f) {
    structure(f$analyses, class = c("mitml.result", "list"))
  }
  expect_equal(
    change(mitml(pool_fits(small, sets)), mitml(pool_fits(large, sets))),
    a
  )
})
