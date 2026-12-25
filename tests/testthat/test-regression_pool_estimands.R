# The survival estimands of a Cox model fitted on imputed data sets
# (R/regression_pool.R): computed in each data set, then pooled.

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", "survival", ...)) {
    skip_if_not_installed(p)
  }
}

cox <- quote(survival::coxph(survival::Surv(time, event) ~ x + g))

estimand_rows <- function(tab) {
  td <- as.data.frame(broom::tidy(tab))
  td[td$estimate_type %in% c("rmst", "risk_diff") & !is.na(td$estimate), ]
}

estimand_tab <- function(fits, ...) {
  table_regression(
    fits,
    show_columns = c("b", "rmst", "rmst_se", "rmst_ci", "rmst_p", "risk_diff"),
    tau = 1,
    at_time = 0.5,
    boot_n = 25L,
    ...
  )
}

test_that("the estimands of each data set are pooled by Rubin's rules", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- pool_fits(cox, sets)
  one <- lapply(fits$analyses, function(f) {
    set.seed(11)
    estimand_rows(estimand_tab(f))
  })
  set.seed(11)
  tab <- estimand_tab(fits)
  got <- estimand_rows(tab)
  expect_equal(nrow(got), 6L)
  for (i in seq_len(6L)) {
    ref <- mice::pool.scalar(
      vapply(one, function(r) r$estimate[i], 1),
      vapply(one, function(r) r$std.error[i]^2, 1),
      n = Inf
    )
    expect_equal(got$estimate[i], ref$qbar, tolerance = 1e-8)
    expect_equal(got$std.error[i], sqrt(ref$t), tolerance = 1e-8)
    expect_equal(got$df[i], ref$df, tolerance = 1e-8)
    half <- stats::qt(0.975, ref$df) * sqrt(ref$t)
    expect_equal(got$conf.low[i], ref$qbar - half, tolerance = 1e-8)
  }
  expect_match(attr(tab, "note"), "(25 replicates)", fixed = TRUE)
  expect_match(attr(tab, "note"), "over [0, 1]", fixed = TRUE)
  # The estimands alone have their tests: the note names the distribution.
  tab <- table_regression(
    fits,
    show_columns = c("b", "risk_diff", "risk_diff_p"),
    at_time = 0.5,
    boot_n = 10L
  )
  expect_match(attr(tab, "note"), "t distribution with Rubin", fixed = TRUE)
  mitml <- structure(fits$analyses, class = c("mitml.result", "list"))
  set.seed(11)
  expect_equal(estimand_rows(estimand_tab(mitml)), got)
  # Another x and another g in the other data sets move every number.
  for (k in 2:3) {
    sets[[k]]$x <- sets[[k]]$x * 1.3 + sets[[k]]$w
    sets[[k]]$g <- rev(sets[[k]]$g)
  }
  set.seed(11)
  b <- estimand_rows(estimand_tab(pool_fits(cox, sets)))
  num <- c("estimate", "std.error", "conf.low", "conf.high", "p.value", "df")
  expect_true(all(as.matrix(got[num]) != as.matrix(b[num])))
})

test_that("data sets that agree give the ordinary estimands", {
  skip_pool()
  d <- pool_sets(1L)[[1L]]
  one <- survival::coxph(survival::Surv(time, event) ~ x + g, d)
  set.seed(5)
  b <- estimand_tab(one)
  end <- .Random.seed
  set.seed(5)
  a <- estimand_tab(pool_fits(cox, rep(list(d), 3L)))
  expect_identical(.Random.seed, end)
  body <- function(tab) {
    tab <- as.data.frame(tab)
    tab[tab$.row_role != "fit_stat", ]
  }
  expect_equal(body(a), body(b), ignore_attr = TRUE)
  cols <- c("term", "estimate", "std.error", "conf.low", "conf.high", "p.value")
  expect_equal(
    estimand_rows(a)[cols],
    estimand_rows(b)[cols],
    tolerance = 1e-8
  )
})

test_that("a horizon read in the data must be the same everywhere", {
  skip_pool()
  sets <- pool_sets(3L)
  rmst <- function(fits) {
    table_regression(
      fits,
      show_columns = c("b", "rmst"),
      tau = "minmax",
      boot_n = 10L
    )
  }
  numeric_only <- quote(survival::coxph(survival::Surv(time, event) ~ x))
  tab <- rmst(pool_fits(numeric_only, sets))
  expect_equal(nrow(estimand_rows(tab)), 1L)
  # Another last time in one data set.
  sets[[2L]]$time <- sets[[2L]]$time * 1.5
  err <- expect_error(rmst(pool_fits(cox, sets)), class = "spicy_unsupported")
  expect_match(conditionMessage(err), "gives another horizon", fixed = TRUE)
  expect_match(
    conditionMessage(err),
    "to a number of at most 4.19",
    fixed = TRUE
  )
})

test_that("a Cox model fitted by with() has its estimands", {
  skip_pool()
  d <- pool_sets(1L)[[1L]]
  a <- with(d, survival::coxph(survival::Surv(time, event) ~ x + g))
  b <- survival::coxph(survival::Surv(time, event) ~ x + g, d)
  set.seed(3)
  ra <- estimand_rows(estimand_tab(a))
  set.seed(3)
  expect_equal(ra, estimand_rows(estimand_tab(b)))
})
