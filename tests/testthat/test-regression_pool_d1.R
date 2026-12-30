# The test of a term of a model fitted on imputed data sets: D1, under
# `partial_f` (R/regression_pool.R).

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", ...)) {
    skip_if_not_installed(p)
  }
}

# The rows of the partial F, one per term: statistic, both df, p-value.
f_rows <- function(tab) {
  td <- as.data.frame(broom::tidy(tab))
  td <- td[td$estimate_type %in% "partial_f" & !is.na(td$estimate), ]
  td[c("term", "statistic", "df", "df.residual", "p.value")]
}

# D1 of the coefficients `terms`, written out from the fits.
by_hand <- function(fits, terms, vcov = stats::vcov) {
  m <- length(fits$analyses)
  k <- length(terms)
  q <- vapply(fits$analyses, function(f) coef(f)[terms], numeric(k))
  q <- matrix(q, nrow = k)
  U <- Reduce(`+`, lapply(fits$analyses, function(f) vcov(f)[terms, terms])) / m
  r <- (1 + 1 / m) * sum(diag(stats::cov(t(q)) %*% solve(U))) / k
  b <- rowMeans(q)
  list(r = r, f = drop(b %*% solve(U) %*% b) / (k * (1 + r)), t = k * (m - 1))
}

test_that("D1 matches mice where Reiter's df hold", {
  skip_pool("mitml", "MASS", "survival")
  sets <- pool_sets()
  pairs <- list(
    lm = list(quote(lm(y ~ x + g)), quote(lm(y ~ x))),
    glm = list(
      quote(glm(z ~ x + g, family = binomial)),
      quote(glm(z ~ x, family = binomial))
    ),
    polr = list(
      quote(MASS::polr(o ~ x + g, Hess = TRUE)),
      quote(MASS::polr(o ~ x, Hess = TRUE))
    ),
    coxph = list(
      quote(survival::coxph(survival::Surv(time, event) ~ x + g)),
      quote(survival::coxph(survival::Surv(time, event) ~ x))
    )
  )
  for (cl in names(pairs)) {
    full <- pool_fits(pairs[[cl]][[1L]], sets)
    null <- pool_fits(pairs[[cl]][[2L]], sets)
    ref <- mice::D1(full, null, dfcom = 200)$result
    rows <- f_rows(table_regression(
      full,
      show_columns = c("b", "partial_f", "partial_p"),
      df = 200
    ))
    got <- rows[rows$term == "gb", ]
    # mice reads the variance of a polr in the numerical Hessian of MASS,
    # the table in the analytic information: the statistic is 4e-8 apart
    # on Windows, the p-value 2e-9.
    polr <- cl == "polr"
    tol <- if (polr) 1e-5 else 1e-8
    expect_equal(got$statistic, ref[[1L]], tolerance = tol, info = cl)
    expect_equal(got$df, ref[[2L]], info = cl)
    expect_equal(got$df.residual, ref[[3L]], tolerance = tol, info = cl)
    if (polr) {
      expect_lt(abs(got$p.value - ref[[4L]]), 1e-6)
    } else {
      expect_equal(got$p.value, ref[[4L]], tolerance = 1e-8, info = cl)
    }
  }
})

test_that("a model tested on z takes the df of Li, Raghunathan and Rubin", {
  skip_pool("mitml")
  sets <- pool_sets()
  for (m in c(5L, 3L)) {
    full <- pool_fits(
      quote(glm(z ~ x + g, family = binomial)),
      sets[seq_len(m)]
    )
    tab <- table_regression(full, show_columns = c("b", "p", "partial_f"))
    rows <- f_rows(tab)
    got <- rows[rows$term == "gb", ]
    h <- by_hand(full, c("gb", "gc"))
    w <- if (h$t > 4) {
      4 + (h$t - 4) * (1 + (1 - 2 / h$t) / h$r)^2
    } else {
      (m - 1) * 3 / 2 * (1 + 1 / h$r)^2
    }
    expect_equal(got$statistic, h$f, tolerance = 1e-8, info = paste(m))
    expect_equal(got$df.residual, w, tolerance = 1e-8, info = paste(m))
    # mitml has both formulas too.
    null <- pool_fits(quote(glm(z ~ x, family = binomial)), sets[seq_len(m)])
    ref <- mitml::testModels(full$analyses, null$analyses, method = "D1")$test
    expect_equal(
      got$statistic,
      ref[[1L, 1L]],
      tolerance = 1e-8,
      info = paste(m)
    )
    expect_equal(
      got$df.residual,
      ref[[1L, 3L]],
      tolerance = 1e-8,
      info = paste(m)
    )
    expect_equal(got$p.value, ref[[1L, 4L]], tolerance = 1e-8, info = paste(m))
    # One coefficient: the square of its own test.
    td <- pool_rows(tab)
    one <- rows[rows$term == "x", ]
    x <- td[td$term == "x", ]
    expect_equal(one$statistic, x$statistic^2)
    expect_equal(one$df.residual, x$df)
    expect_equal(one$p.value, x$p.value)
  }
  expect_match(
    attr(tab, "note"),
    "D1 Wald test over the imputed data sets",
    fixed = TRUE
  )
})

test_that("few data sets with finite df follow the Stata manual, capped", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(lm(y ~ x + g)), sets)
  h <- by_hand(fits, c("gb", "gc"))
  lambda <- h$r / (1 + h$r)
  old <- 2 / lambda^2
  obs <- 237 / 239 * 236 * (1 - lambda)
  got <- f_rows(table_regression(fits, show_columns = c("b", "partial_f")))
  got <- got[got$term == "gb", ]
  expect_equal(got$statistic, h$f, tolerance = 1e-10)
  expect_equal(got$df.residual, 1.5 * old * obs / (old + obs), tolerance = 1e-8)
  # Little missing information: never more df than the complete data.
  expect_equal(.mi_d1_df(2, 3, 0.01, 50), 50)
  # None at all: the test of the complete data.
  expect_equal(.mi_d1_df(2, 3, 0, 50), 50)
  expect_equal(.mi_d1_df(2, 5, 0, Inf), Inf)
})

test_that("too few complete-data df leave the test out, and the note says so", {
  skip_pool()
  expect_true(is.na(.mi_d1_df(2, 5, 0.3, 5)))
  expect_true(is.na(.mi_d1_df(2, 5, 0.3, 6)))
  expect_gt(.mi_d1_df(2, 5, 0.3, 12), 4)
  sets <- lapply(pool_sets(), function(d) d[c(1:9, 201:200), ])
  sets <- lapply(sets, function(d) {
    d$g <- factor(rep(c("a", "b", "c"), length.out = nrow(d)))
    d$x <- d$x + stats::rnorm(nrow(d), sd = 0.6)
    d
  })
  fits <- withr::with_seed(1, pool_fits(quote(lm(y ~ x + g + w + event)), sets))
  tab <- table_regression(fits, show_columns = c("b", "partial_f"))
  rows <- f_rows(tab)
  expect_false("gb" %in% rows$term)
  expect_true("x" %in% rows$term)
  expect_match(attr(tab, "note"), "Partial F left empty", fixed = TRUE)
})

test_that("the hypothesis follows partial_type, and the variance vcov", {
  skip_pool("clubSandwich")
  sets <- pool_sets()
  sets <- lapply(sets, transform, h = factor(event))
  call <- quote(lm(y ~ x + g * h))
  fits <- pool_fits(call, sets)
  # Without missing information, the F of the ordinary table.
  same <- pool_fits(call, rep(sets[1L], 3L))
  one <- eval(call, sets[[1L]])
  for (type in c("II", "III")) {
    a <- f_rows(table_regression(
      same,
      show_columns = c("b", "partial_f"),
      partial_type = type
    ))
    b <- f_rows(table_regression(
      one,
      show_columns = c("b", "partial_f"),
      partial_type = type
    ))
    # The Type II Wald test of a term with an interaction is not the F of
    # the two compared models: the terms without one.
    if (type == "II") {
      a <- a[!a$term %in% c("h1", "gb", "gc"), ]
      b <- b[!b$term %in% c("h1", "gb", "gc"), ]
    }
    expect_equal(a, b, tolerance = 1e-8, ignore_attr = TRUE, info = type)
  }
  # A robust variance: one number of df, or a refusal that asks for it.
  hc <- f_rows(table_regression(
    fits,
    show_columns = c("b", "partial_f"),
    vcov = "HC3"
  ))
  h <- by_hand(fits, c("gb:h1", "gc:h1"), function(f) {
    sandwich::vcovHC(f, "HC3")
  })
  expect_equal(hc$statistic[hc$term == "gb:h1"], h$f, tolerance = 1e-8)
  err <- expect_error(
    table_regression(
      fits,
      show_columns = c("b", "partial_f"),
      vcov = "CR2",
      cluster = ~id
    ),
    class = "spicy_unsupported"
  )
  expect_match(conditionMessage(err), "Set it with `df`", fixed = TRUE)
  cr <- f_rows(table_regression(
    fits,
    show_columns = c("b", "partial_f"),
    vcov = "CR2",
    cluster = ~id,
    df = "clusters"
  ))
  expect_equal(nrow(cr), 6L)
  # Two clusters cannot test the two coefficients of a term.
  two <- pool_fits(quote(lm(y ~ x + g)), rep(sets[1L], 3L))
  half <- rep(1:2, length.out = 240L)
  expect_warning(
    r <- f_rows(table_regression(
      two,
      show_columns = c("b", "partial_f"),
      vcov = "CR1",
      cluster = half,
      df = 1
    )),
    class = "spicy_undefined_stat"
  )
  expect_false("gb" %in% r$term)
  # In a table of several models, the warning names the model.
  expect_warning(
    table_regression(
      list(one = fits, two = two),
      show_columns = c("b", "partial_f"),
      vcov = list("classical", "CR1"),
      cluster = list(NULL, half),
      df = 1
    ),
    "partial F of `g` in two is not computed",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
})

test_that("partial_chi2 is refused for a pooled model, and F shown beside it", {
  skip_pool("nnet")
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(glm(z ~ x + g, family = binomial)), sets)
  expect_error(
    table_regression(fits, show_columns = c("b", "partial_chi2")),
    class = "spicy_unsupported"
  )
  one <- glm(z ~ x + g, binomial, sets[[1L]])
  tab <- table_regression(
    list(a = fits, b = one),
    show_columns = c("b", "partial_f", "partial_chi2", "partial_p")
  )
  td <- as.data.frame(broom::tidy(tab))
  expect_setequal(td$model_id[td$estimate_type == "partial_f"], "a")
  expect_setequal(td$model_id[td$estimate_type == "partial_chi2"], "b")
  # A multinomial model has no term test, pooled or not.
  mn <- pool_fits(quote(nnet::multinom(o ~ x, trace = FALSE)), sets)
  expect_error(
    table_regression(mn, show_columns = c("b", "partial_f")),
    class = "spicy_invalid_input"
  )
})

test_that("the cluster-robust variance of a polr reaches the term tests", {
  skip_pool("MASS")
  sets <- pool_sets()
  tab <- table_regression(
    pool_fits(quote(MASS::polr(o ~ x + g, Hess = TRUE)), sets),
    vcov = "CR1",
    cluster = sets[[1L]]$id,
    show_columns = c("b", "partial_f"),
    output = "long"
  )
  tab <- as.data.frame(tab)
  # A term of one coefficient has the test of that coefficient.
  x <- tab[tab$term == "x", ]
  b <- x[x$estimate_type == "B", ]
  f <- x[x$estimate_type == "partial_f", ]
  expect_equal(f$statistic, b$statistic^2, tolerance = 1e-10)
  expect_equal(f$p.value, b$p.value, tolerance = 1e-8)
})

test_that("a term without a test in each data set has none when pooled", {
  skip_pool("lme4")
  sets <- pool_sets(3L)
  two <- rep(1:2, length.out = 240L)
  calls <- list(quote(lm(y ~ x * g)), quote(lme4::lmer(y ~ x * g + (1 | id))))
  for (cl in calls) {
    fits <- pool_fits(cl, sets)
    for (type in c("II", "III")) {
      w <- capture_warnings(
        tab <- table_regression(
          fits,
          vcov = "CR1",
          cluster = two,
          partial_type = type,
          show_columns = c("b", "partial_f"),
          output = "long"
        )
      )
      f <- tab[tab$estimate_type == "partial_f", ]
      for (term in c("g", "x:g")) {
        expect_true(
          any(grepl(sprintf("partial F of `%s` in the model", term), w)),
          info = paste(type, term)
        )
      }
      expect_true(all(f$term == "x"), info = type)
      expect_true(all(is.finite(f$statistic) & f$statistic >= 0))
    }
  }
})
