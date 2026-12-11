# Coverage tests for R/abort.R cluster-resolution helpers.
# These exercise the internal `resolve_cluster()`, `cluster_lookup_data()`,
# `resolve_cluster_arg()` and `extract_arg_column_name()` utilities directly
# with real `lm()` fits, hitting the formula / string / fallback / na.action
# branches that the public `table_regression()` path does not reach on its own.

# ---- extract_arg_column_name: symbol literally named "NULL" -----------------

test_that("extract_arg_column_name returns NA for a symbol named 'NULL'", {
  # A bare `NULL` captured as a symbol must not be mistaken for a column.
  expect_true(is.na(spicy:::extract_arg_column_name(as.symbol("NULL"))))
})


# ---- resolve_cluster: NULL passthrough --------------------------------------

test_that("resolve_cluster returns NULL when cluster is NULL", {
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_null(spicy:::resolve_cluster(NULL, fit))
})


# ---- resolve_cluster: empty formula errors ----------------------------------

test_that("resolve_cluster errors on a formula with no variables", {
  fit <- lm(mpg ~ wt, data = mtcars)
  expect_error(
    spicy:::resolve_cluster(~1, fit),
    class = "spicy_invalid_input"
  )
})


# ---- resolve_cluster + cluster_lookup_data: variable found in model.frame ----

test_that("resolve_cluster finds a formula variable that is in model.frame", {
  fit <- lm(mpg ~ wt + factor(gear), data = mtcars)
  res <- spicy:::resolve_cluster(~wt, fit)
  expect_equal(length(res), nrow(mtcars))
  expect_equal(unname(res), mtcars$wt)
})

test_that("cluster_lookup_data hits model.frame and reports tried_original = FALSE", {
  fit <- lm(mpg ~ wt + factor(gear), data = mtcars)
  src <- spicy:::cluster_lookup_data(fit, "wt")
  expect_length(src$missing, 0L)
  expect_false(src$tried_original)
  expect_true("wt" %in% src$available)
})


# ---- cluster_lookup_data: fallback to fit$call$data -------------------------

test_that("cluster_lookup_data falls back to original data for an off-model column", {
  df <- mtcars
  df$clinic <- factor(rep(letters[1:4], length.out = nrow(df)))
  fit <- lm(mpg ~ wt, data = df) # `clinic` not in the model frame
  src <- spicy:::cluster_lookup_data(fit, "clinic")
  expect_length(src$missing, 0L)
  expect_true(src$tried_original)
  expect_equal(nrow(src$df), nrow(df))
})

test_that("resolve_cluster resolves a string cluster from the original data", {
  df <- mtcars
  df$clinic <- factor(rep(letters[1:4], length.out = nrow(df)))
  fit <- lm(mpg ~ wt, data = df)
  res <- spicy:::resolve_cluster("clinic", fit)
  expect_equal(res, df$clinic)
})


# ---- cluster_lookup_data: na.action row-subsetting --------------------------

test_that("cluster_lookup_data subsets original data via na.action to match nobs", {
  df <- mtcars
  df$clinic <- factor(rep(letters[1:4], length.out = nrow(df)))
  df$wt[c(2, 5)] <- NA # two rows dropped by lm()
  fit <- lm(mpg ~ wt, data = df)
  expect_lt(stats::nobs(fit), nrow(df)) # precondition: rows were dropped
  src <- spicy:::cluster_lookup_data(fit, "clinic")
  expect_length(src$missing, 0L)
  expect_true(src$tried_original)
  expect_equal(nrow(src$df), stats::nobs(fit))
  # The dropped rows (2, 5) are gone.
  expect_equal(src$df$clinic, df$clinic[-c(2, 5)])
  # Rows renamed after the fit: the model frame's row names are no
  # longer the data's, and na.action alone drops the rows.
  rownames(df) <- paste0("r", seq_len(nrow(df)))
  src <- spicy:::cluster_lookup_data(fit, "clinic")
  expect_equal(nrow(src$df), stats::nobs(fit))
  expect_equal(src$df$clinic, df$clinic[-c(2, 5)])
  # The cluster-robust SE are sandwich's on the model's rows.
  skip_if_not_installed("sandwich")
  se <- table_regression(
    fit,
    vcov = "CR1",
    cluster = "clinic",
    output = "long"
  )
  se <- se$std.error[se$term == "wt" & se$estimate_type == "B"]
  # CR1 is sandwich's HC0 with its G / (G - 1) cluster adjustment.
  v <- sandwich::vcovCL(fit, cluster = df$clinic[-c(2, 5)], type = "HC0")
  expect_equal(se, sqrt(v["wt", "wt"]), tolerance = 1e-10)
})


# ---- cluster_lookup_data: last-resort branch (no attached data) -------------

test_that("cluster_lookup_data reports missing when fit has no data and var absent", {
  # Fit built from loose vectors: fit$call$data is NULL, so the original-data
  # fallback cannot fire and the last-resort model.frame report is used.
  y <- mtcars$mpg
  x <- mtcars$wt
  fit <- lm(y ~ x)
  expect_null(fit$call$data)
  src <- spicy:::cluster_lookup_data(fit, "nope")
  expect_equal(src$missing, "nope")
  expect_false(src$tried_original)
})

test_that("resolve_cluster errors for a string column absent everywhere", {
  y <- mtcars$mpg
  x <- mtcars$wt
  fit <- lm(y ~ x)
  expect_error(
    spicy:::resolve_cluster("nope", fit),
    class = "spicy_invalid_input"
  )
})


# ---- resolve_cluster_arg: per-model list length mismatch --------------------

test_that("resolve_cluster_arg errors when a cluster list length != models length", {
  models <- list(lm(mpg ~ wt, mtcars), lm(mpg ~ hp, mtcars))
  expect_error(
    spicy:::resolve_cluster_arg(list(~gear), models), # 1 cluster, 2 models
    class = "spicy_invalid_input"
  )
})

test_that("resolve_cluster_arg resolves a per-model list of formulas", {
  models <- list(lm(mpg ~ wt, mtcars), lm(mpg ~ hp, mtcars))
  res <- spicy:::resolve_cluster_arg(list(~gear, ~carb), models)
  expect_length(res, 2L)
  expect_equal(length(res[[1]]), nrow(mtcars))
  expect_equal(unname(res[[1]]), mtcars$gear)
  expect_equal(unname(res[[2]]), mtcars$carb)
})


# ---- spicy_abort(): a refined leaf carries its parent ----------------------

test_that("spicy_abort() signals a refined leaf class with its parent", {
  pairs <- list(
    c("spicy_missing_column", "spicy_invalid_input"),
    c("spicy_wrong_regime", "spicy_invalid_data"),
    c("spicy_not_implemented", "spicy_unsupported")
  )
  for (pair in pairs) {
    err <- expect_error(
      spicy:::spicy_abort("x", class = pair[[1L]]),
      class = pair[[2L]]
    )
    expect_identical(class(err)[1:3], c(pair, "spicy_error"))
  }
  # Named twice, the parent is listed once.
  err <- expect_error(spicy:::spicy_abort(
    "x",
    class = c("spicy_missing_column", "spicy_invalid_input")
  ))
  expect_identical(sum(class(err) == "spicy_invalid_input"), 1L)
  # Any other leaf is left as it is.
  err <- expect_error(spicy:::spicy_abort("x", class = "spicy_invalid_input"))
  expect_identical(class(err)[1:2], c("spicy_invalid_input", "spicy_error"))
})

# ---- a cluster vector on the rows before the fit dropped some ----------------

.align_data <- function() {
  set.seed(11)
  n <- 120L
  d <- data.frame(
    id = factor(rep(seq_len(30L), each = 4L)),
    x = stats::rnorm(n),
    g = factor(sample(c("a", "b"), n, TRUE)),
    time = stats::rexp(n),
    status = stats::rbinom(n, 1L, 0.7)
  )
  d$y <- 1 + d$x + stats::rnorm(n)
  d$yb <- stats::rbinom(n, 1L, 0.5)
  d$x[c(3L, 40L, 77L)] <- NA
  tibble::as_tibble(d)
}

.align_se <- function(tbl) {
  x <- broom::tidy(tbl)
  x <- x[!is.na(x$std.error), ]
  stats::setNames(x$std.error, paste(x$term, x$estimate_type))
}

test_that("a cluster vector of the data is aligned on the rows the fit kept", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- .align_data()
  fits <- list(
    survival::coxph(survival::Surv(time, status) ~ x + g, data = d),
    stats::lm(y ~ x + g, data = d),
    stats::glm(yb ~ x + g, data = d, family = stats::binomial())
  )
  for (f in fits) {
    by_vec <- .align_se(table_regression(f, vcov = "CR0", cluster = d$id))
    by_name <- .align_se(table_regression(f, vcov = "CR0", cluster = "id"))
    expect_gt(length(by_vec), 0L)
    expect_equal(by_vec, by_name, tolerance = 1e-10)
  }
  # Fitted inside a function, on a data frame local to it.
  local_fit <- (function() {
    dl <- d
    stats::lm(y ~ x + g, data = dl)
  })()
  expect_equal(
    .align_se(table_regression(local_fit, vcov = "CR0", cluster = d$id)),
    .align_se(table_regression(fits[[2L]], vcov = "CR0", cluster = "id")),
    tolerance = 1e-10
  )
})

test_that("the dropped rows are read where the fit keeps them", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("sandwich")
  d <- .align_data()
  d$yp <- stats::plogis(d$y - 1)
  d$cnt <- stats::rpois(nrow(d), 1)
  fits <- list(
    betareg::betareg(yp ~ x, data = d),
    pscl::zeroinfl(cnt ~ x | 1, data = d),
    glmmTMB::glmmTMB(y ~ x + (1 | id), data = d)
  )
  for (f in fits) {
    expect_length(spicy:::.fit_na_action(f), 3L)
    expect_equal(
      .align_se(table_regression(f, vcov = "CR1", cluster = d$id)),
      .align_se(table_regression(f, vcov = "CR1", cluster = "id")),
      tolerance = 1e-10
    )
  }
  # mlogit: a cluster per choice situation, rows dropped per alternative.
  fake <- structure(list(), class = "mlogit")
  expect_identical(spicy:::.align_cluster_to_fit(1:5, fake), 1:5)
})

test_that("a cluster column of a polr whose weights sum to its rows by rounding", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich")
  d <- .align_data()
  d$yo <- factor(rep(c("l", "m", "h"), length.out = nrow(d)), c("l", "m", "h"))
  kept <- !is.na(d$x)
  set.seed(5)
  d$w <- stats::runif(nrow(d), 0.5, 1.5)
  d$w <- d$w / mean(d$w[kept])
  # nobs() is the sum of the weights. One weight is lowered so that the sum
  # falls short of the number of rows on every platform: left to the
  # rounding of the division, it does on some and not on others.
  i <- which(kept)[1L]
  d$w[i] <- d$w[i] * (1 - 1e-10)
  # (Non-integer weights: the start of polr() warns through glm.)
  f <- suppressWarnings(MASS::polr(yo ~ x, data = d, weights = w, Hess = TRUE))
  expect_lt(stats::nobs(f), sum(kept))
  expect_equal(
    .align_se(table_regression(f, vcov = "CR1", cluster = "id")),
    .align_se(table_regression(f, vcov = "CR1", cluster = d$id[kept])),
    tolerance = 1e-10
  )
  # The table counts the rows, not one less.
  expect_equal(broom::glance(table_regression(f))$nobs, sum(kept))
})

test_that("a missing cluster id on a dropped row goes with it, on a kept row it is refused", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  d <- .align_data()
  f <- stats::lm(y ~ x + g, data = d)
  id <- d$id
  id[3L] <- NA
  expect_equal(
    .align_se(table_regression(f, vcov = "CR0", cluster = id)),
    .align_se(table_regression(f, vcov = "CR0", cluster = "id")),
    tolerance = 1e-10
  )
  id[4L] <- NA
  expect_error(
    table_regression(f, vcov = "CR0", cluster = id),
    class = "spicy_invalid_input"
  )
})

test_that("a cluster vector of another length, or under `subset`, is still refused", {
  skip_on_cran()
  d <- .align_data()
  f <- stats::lm(y ~ x + g, data = d)
  expect_identical(
    spicy:::.align_cluster_to_fit(d$id[-1L], f),
    d$id[-1L]
  )
  expect_identical(spicy:::.align_cluster_to_fit(NULL, f), NULL)
  keep_g <- "a"
  fs <- stats::lm(y ~ x, data = d, subset = g == keep_g)
  expect_identical(spicy:::.align_cluster_to_fit(d$id, fs), d$id)
  err <- expect_error(
    table_regression(fs, vcov = "CR0", cluster = d$id),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "give the column name", fixed = TRUE)
  # The column name reads the rows the model used.
  expect_s3_class(
    table_regression(fs, vcov = "CR0", cluster = "id"),
    "spicy_regression_table"
  )
  # A fit that dropped nothing leaves the vector as it is.
  f_all <- stats::lm(y ~ g, data = d)
  expect_identical(spicy:::.align_cluster_to_fit(d$id, f_all), d$id)
})
