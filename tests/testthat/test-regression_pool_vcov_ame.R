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
