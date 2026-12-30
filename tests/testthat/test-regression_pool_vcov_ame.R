# The robust variances and the average marginal effects of a model fitted
# on imputed data sets: computed in each, then pooled (R/regression_pool.R).

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", ...)) {
    skip_if_not_installed(p)
  }
}

# Rubin's rules written out, from one row per data set.
rubin <- function(q, se, df_com) {
  m <- nrow(q)
  within <- colMeans(se^2)
  extra <- (1 + 1 / m) * apply(q, 2L, stats::var)
  total <- within + extra
  lambda <- extra / total
  old <- (m - 1) / lambda^2
  obs <- (df_com + 1) / (df_com + 3) * df_com * (1 - lambda)
  list(
    estimate = unname(colMeans(q)),
    std.error = unname(sqrt(total)),
    df = unname(if (all(is.finite(df_com))) old * obs / (old + obs) else old)
  )
}

expect_pooled <- function(rows, ref, tol = 1e-8) {
  for (col in names(ref)) {
    expect_equal(rows[[col]], ref[[col]], tolerance = tol, info = col)
  }
}

test_that("a heteroskedasticity-robust variance is pooled", {
  skip_pool("sandwich")
  fits <- pool_fits(quote(lm(y ~ x + g)))
  rows <- pool_rows(table_regression(fits, vcov = "HC3"))
  q <- t(vapply(fits$analyses, coef, numeric(4)))
  se <- t(vapply(
    fits$analyses,
    function(f) sqrt(diag(sandwich::vcovHC(f, "HC3"))),
    numeric(4)
  ))
  expect_pooled(rows, rubin(q, se, 236), 1e-10)
})

test_that("a cluster-robust variance reads the clusters of each data set", {
  skip_pool("clubSandwich", "mice")
  sets <- pool_sets()
  # Other clusters in each data set: an imputed cluster variable.
  sets <- lapply(seq_along(sets), function(k) {
    transform(sets[[k]], id = rev(id), id2 = factor((as.integer(id) + k) %/% 2))
  })
  fits <- pool_fits(quote(lm(y ~ x + g)), sets)
  hand <- function(ids) {
    test <- Map(
      function(f, cl) clubSandwich::coef_test(f, "CR2", cluster = cl),
      fits$analyses,
      ids
    )
    get <- function(col) t(vapply(test, function(x) x[[col]], numeric(4)))
    rubin(get("beta"), get("SE"), colMeans(get("df_Satt")))
  }
  id2 <- lapply(sets, function(d) d$id2)
  for (cl in list(~id2, "id2")) {
    tab <- table_regression(fits, vcov = "CR2", cluster = cl)
    expect_pooled(pool_rows(tab), hand(id2))
  }
  tab <- table_regression(fits, vcov = "CR2", cluster = ~id2)
  expect_match(attr(tab, "note"), "(CR2), clusters by id2", fixed = TRUE)
  # A vector is the same clusters in every data set.
  id <- sets[[1L]]$id
  expect_pooled(
    pool_rows(table_regression(fits, vcov = "CR2", cluster = id)),
    hand(rep(list(id), 5L))
  )
  # In a list of models, and in a stack.
  for (lay in c("columns", "stacked")) {
    tab <- table_regression(
      list(a = fits, b = lm(y ~ x, sets[[1L]])),
      vcov = list("CR2", "classical"),
      cluster = list(~id2, NULL),
      layout = lay
    )
    rows <- pool_rows(tab)
    expect_pooled(rows[rows$model_id == "a", ], hand(id2))
  }
  # CR1S tests on the number of clusters, then on the pooled df.
  tab <- table_regression(fits, vcov = "CR1S", cluster = ~id)
  expect_match(
    attr(tab, "note"),
    "cluster-robust (CR1S), clusters",
    fixed = TRUE
  )
  expect_error(
    table_regression(fits, vcov = "CR2", cluster = ~nowhere),
    class = "spicy_error"
  )
})

test_that("variables of unequal length around a fit are not its data", {
  skip_on_cran()
  around <- function(n_cluster) {
    y <- stats::rnorm(20)
    x <- stats::rnorm(20)
    g <- rep_len(1:4, n_cluster)
    .cluster_data_with(stats::lm(y ~ x), "g")
  }
  expect_named(around(20), c("y", "x", "g"))
  expect_null(around(24))
})

test_that("the average marginal effects are pooled", {
  skip_pool("marginaleffects", "MASS", "broom")
  # The engine gives its notice about the data once per session: this test
  # asks for it again, whichever test ran before.
  withr::local_options(marginaleffects_modeldata_from_environment = TRUE)
  sets <- pool_sets()
  calls <- pool_calls()
  calls$interaction <- quote(glm(z ~ log(w) * g + x, family = binomial))
  for (cl in c("lm", "glm", "interaction", "polr")) {
    fits <- pool_fits(calls[[cl]], sets)
    # No warning about the data of a fit made by with().
    expect_no_warning(
      tab <- table_regression(
        fits,
        show_columns = c("b", "ame", "ame_se", "ame_p", "ame_df")
      )
    )
    td <- as.data.frame(broom::tidy(tab))
    rows <- td[td$estimate_type == "ame" & !is.na(td$estimate), ]
    by_fit <- lapply(seq_along(sets), function(k) {
      f <- fits$analyses[[k]]
      as.data.frame(suppressWarnings(
        marginaleffects::avg_slopes(f, newdata = sets[[k]])
      ))
    })
    get <- function(col) t(vapply(by_fit, `[[`, by_fit[[1L]][[col]], col))
    ref <- rubin(
      get("estimate"),
      get("std.error"),
      if (cl == "lm") 236 else Inf
    )
    # The rows of marginaleffects come in another order.
    at <- match(round(rows$estimate, 6), round(ref$estimate, 6))
    expect_false(anyNA(at), info = cl)
    expect_pooled(rows, lapply(ref, `[`, at), 1e-5)
  }
  # One sentence for the tests, whatever they test.
  fits <- pool_fits(calls$lm, sets)
  note <- attr(
    table_regression(fits, show_columns = c("b", "p", "ame", "ame_p")),
    "note"
  )
  expect_match(note, "Barnard-Rubin df", fixed = TRUE)
  expect_no_match(note, "smallest", fixed = TRUE)
})

test_that("the AME are pooled when a predictor is gone since the fits", {
  skip_pool("marginaleffects")
  # The model frame, which holds it, is read then, and the table says so once.
  withr::local_options(marginaleffects_modeldata_from_environment = TRUE)
  sets <- pool_sets(3L)
  outside <- sets[[1L]]$w
  fits <- mice::as.mira(lapply(sets, function(d) with(d, lm(y ~ x + outside))))
  rm(outside)
  expect_warning(
    tab <- table_regression(fits, show_columns = c("b", "ame", "ame_se")),
    "computed on the model frame",
    class = "spicy_fallback"
  )
  td <- as.data.frame(broom::tidy(tab))
  rows <- td[td$estimate_type == "ame", ]
  rows <- rows[match(c("x", "outside"), rows$term), ]
  # The AME of a linear predictor is its coefficient.
  q <- t(vapply(fits$analyses, function(f) coef(f)[-1L], numeric(2)))
  se <- t(vapply(
    fits$analyses,
    function(f) sqrt(diag(vcov(f)))[-1L],
    numeric(2)
  ))
  ref <- rubin(q, se, 237)
  expect_pooled(rows, ref[c("estimate", "std.error")], 1e-5)
})

test_that("a constant kept outside the imputed data leaves the AME right", {
  skip_pool()
  skip_if_not_installed("marginaleffects", "1.0.0")
  withr::local_options(marginaleffects_modeldata_from_environment = TRUE)
  sets <- pool_sets(3L)
  m <- 0.5
  ame <- function(fits) {
    tab <- table_regression(fits, show_columns = c("b", "ame", "ame_se"))
    td <- as.data.frame(broom::tidy(tab))
    td[td$estimate_type == "ame", c("term", "estimate", "std.error")]
  }
  calls <- list(
    quote(glm(z ~ x + I(w > m), family = binomial)),
    quote(lm(y ~ x + I(w - m)))
  )
  for (cl in calls) {
    bare <- mice::as.mira(lapply(sets, function(d) eval(cl, d)))
    cl$data <- quote(d)
    with_data <- mice::as.mira(lapply(sets, function(d) eval(cl)))
    # Only the reason of the empty cells of `I(w > m)`.
    if (">" %in% all.names(cl)) {
      expect_warning(got <- ame(bare), class = "spicy_undefined_stat")
    } else {
      expect_no_warning(got <- ame(bare))
    }
    expect_false(is.na(got$estimate[got$term == "x"]))
    expect_equal(got, suppressWarnings(ame(with_data)), tolerance = 1e-6)
  }
})

test_that("a constant changed since the fits refuses the pooled AME", {
  skip_pool("marginaleffects")
  m <- 0.5
  sets <- pool_sets(3L)
  fits <- mice::as.mira(lapply(sets, function(d) with(d, lm(y ~ x + I(w > m)))))
  m <- 0.2
  expect_warning(
    tab <- table_regression(fits, show_columns = c("b", "ame")),
    "keeps `I(w > m)`, from which `w` cannot be read back",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  td <- as.data.frame(broom::tidy(tab))
  expect_gt(sum(td$estimate_type == "B"), 0L)
  expect_true(all(is.na(td$estimate[td$estimate_type == "ame"])))
})

test_that("the AME of the outcome levels are pooled one by one", {
  skip_pool("marginaleffects", "nnet")
  sets <- pool_sets(3L)
  fits <- pool_fits(pool_calls()$multinom, sets)
  tab <- table_regression(fits, show_columns = c("b", "ame", "ame_se"))
  td <- as.data.frame(broom::tidy(tab))
  rows <- td[td$estimate_type == "ame" & !is.na(td$estimate), ]
  expect_equal(nrow(rows), 9L)
  by_fit <- lapply(seq_along(sets), function(k) {
    as.data.frame(suppressWarnings(
      marginaleffects::avg_slopes(fits$analyses[[k]], newdata = sets[[k]])
    ))
  })
  get <- function(col) t(vapply(by_fit, `[[`, numeric(9), col))
  ref <- rubin(get("estimate"), get("std.error"), Inf)
  expect_equal(sort(rows$estimate), sort(ref$estimate), tolerance = 1e-6)
  expect_equal(sort(rows$std.error), sort(ref$std.error), tolerance = 1e-4)
})

test_that("mblogit fits are pooled as multinom fits, robust variance too", {
  skip_pool("marginaleffects", "nnet", "mclogit", "sandwich")
  skip_if_not_installed("sandwich", "3.1-2")
  sets <- pool_sets(3L)
  mb <- pool_fits(pool_calls()$mblogit, sets)
  mn <- pool_fits(
    quote(nnet::multinom(
      o ~ x + g,
      trace = FALSE,
      reltol = 1e-14,
      maxit = 1000,
      Hess = TRUE
    )),
    sets
  )
  se <- list()
  for (v in c("classical", "HC0", "CR0", "CR1")) {
    tab <- function(fits) {
      table_regression(
        fits,
        vcov = v,
        cluster = if (startsWith(v, "CR")) sets[[1L]]$id,
        show_columns = c("b", "se", "ame", "ame_se")
      )
    }
    a <- tab(mb)
    b <- tab(mn)
    expect_identical(attr(a, "note"), attr(b, "note"))
    ta <- as.data.frame(broom::tidy(a))
    tb <- as.data.frame(broom::tidy(b))
    expect_identical(ta$term, tb$term)
    for (type in c("B", "ame")) {
      on <- ta$estimate_type == type & !is.na(ta$estimate)
      expect_gte(sum(on), 8L)
      # Two optimizers, 1e-5 apart on the standard errors of the AME.
      expect_equal(ta$estimate[on], tb$estimate[on], tolerance = 1e-3)
      expect_lt(max(abs(ta$std.error[on] / tb$std.error[on] - 1)), 3e-3)
    }
    se[[v]] <- ta$std.error[!is.na(ta$std.error)]
  }
  expect_gt(max(abs(se$HC0 / se$classical - 1)), 0.01)
  expect_gt(max(abs(se$CR1 / se$HC0 - 1)), 0.01)
  expect_true(all(se$CR0 < se$CR1))
})

test_that("the AME of a transformed predictor are pooled, on the row of its term", {
  skip_pool("marginaleffects")
  # with() leaves no `data` in the call of the fits: x cannot be read back
  # from a model frame that holds I(x^2) or cbind(x, w).
  sets <- pool_sets(3L)
  calls <- list(
    quote(lm(y ~ log(w) + x)),
    quote(lm(y ~ I(x^2) + g)),
    quote(lm(y ~ cbind(x, w))),
    quote(glm(z ~ log(w) + g, family = binomial)),
    quote(glm(z ~ I(x^2) + w, family = binomial))
  )
  on <- list(
    c(w = "log(w)", x = "x"),
    c(x = "I(x^2)"),
    c(x = "cbind(x, w)x", w = "cbind(x, w)w"),
    c(w = "log(w)"),
    c(x = "I(x^2)", w = "w")
  )
  for (i in seq_along(calls)) {
    fits <- pool_fits(calls[[i]], sets)
    expect_no_warning(
      tab <- table_regression(fits, show_columns = c("b", "ame", "ame_se"))
    )
    td <- as.data.frame(broom::tidy(tab))
    rows <- td[td$estimate_type == "ame", ]
    rows <- rows[match(on[[i]], rows$term), ]
    expect_false(anyNA(rows$estimate), info = deparse(calls[[i]]))
    # Each model fitted again with its data, for the engine to read them,
    # and a step below its default, which bends `log(w)` by 3e-6.
    by_fit <- lapply(sets, function(d) {
      cl <- calls[[i]]
      cl$data <- d
      a <- marginaleffects::avg_slopes(eval(cl), newdata = d, eps = 1e-5)
      a <- as.data.frame(a)
      a[match(names(on[[i]]), a$term), ]
    })
    k <- length(on[[i]])
    get <- function(col) {
      matrix(unlist(lapply(by_fit, `[[`, col)), ncol = k, byrow = TRUE)
    }
    ref <- rubin(get("estimate"), get("std.error"), Inf)
    expect_equal(rows$estimate, ref$estimate, tolerance = 1e-6)
    expect_equal(rows$std.error, ref$std.error, tolerance = 1e-4)
  }
})

test_that("the AME of a predictor held only in a comparison keep their levels", {
  skip_pool("marginaleffects")
  sets <- lapply(pool_sets(3L), transform, g = as.character(g))
  lv <- "b"
  ame <- function(fit, ...) {
    td <- as.data.frame(broom::tidy(
      table_regression(fit, show_columns = c("b", "ame"), ...)
    ))
    td[td$estimate_type == "ame" & startsWith(td$term, "g"), ]
  }
  calls <- list(
    quote(lm(y ~ x + I(g %in% lv))),
    quote(glm(z ~ x + I(g %in% lv), family = binomial))
  )
  for (cl in calls) {
    fits <- lapply(sets, function(d) {
      cl$data <- d
      eval(cl)
    })
    one <- ame(fits[[1L]])
    expect_identical(one$term, c("gb", "gc"))
    expect_equal(one$estimate[2L], 0)
    # c is not told from a: the effect is 0 in every data set, and was
    # that of b.
    pooled <- ame(mice::as.mira(fits))
    expect_identical(pooled$term, c("gb", "gc"))
    each <- vapply(fits, function(f) ame(f)$estimate, numeric(2))
    expect_equal(pooled$estimate, rowMeans(each), tolerance = 1e-8)
  }
})

test_that("the AME rows of a mixed model name the levels of such a predictor", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  d <- transform(pool_sets(1L)[[1L]], g = as.character(g))
  fit <- lme4::lmer(y ~ x + I(g == "b") + (1 | id), data = d)
  long <- suppressMessages(table_regression(
    fit,
    show_columns = c("b", "ame"),
    output = "long"
  ))
  rows <- long[long$estimate_type == "ame" & startsWith(long$term, "g"), ]
  expect_identical(rows$term, c("ga", "gb", "gc"))
  expect_identical(rows$is_reference, c(TRUE, FALSE, FALSE))
  rows <- rows[!rows$is_reference, ]
  expect_equal(
    rows$estimate,
    c(lme4::fixef(fit)[["I(g == \"b\")TRUE"]], 0),
    tolerance = 1e-6
  )
})

test_that("the clusters are read beside a constant kept outside the data", {
  skip_pool("clubSandwich")
  sets <- pool_sets(3L)
  m <- 0.5
  bare <- lapply(sets, function(d) with(d, lm(y ~ x + I(w - m))))
  full <- lapply(sets, function(d) lm(y ~ x + I(w - m), data = d))
  se <- function(fit) {
    pool_rows(table_regression(fit, vcov = "CR2", cluster = ~id))$std.error
  }
  expect_length(se(full[[1L]]), 3L)
  expect_equal(se(bare[[1L]]), se(full[[1L]]), tolerance = 1e-10)
  expect_equal(
    se(mice::as.mira(bare)),
    se(mice::as.mira(full)),
    tolerance = 1e-10
  )
  # A cluster beside the fit but not among its data stays unknown.
  outside <- sets[[1L]]$id
  expect_error(
    table_regression(bare[[1L]], vcov = "CR2", cluster = ~outside),
    "unknown variable",
    class = "spicy_error"
  )
})
