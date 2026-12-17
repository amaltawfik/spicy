# The cluster of a weighted clm and of an rms fit that lost rows
# (R/vcov.R, R/abort.R). The reference is the fit on the rows it used,
# or, for the weights of a clm, the data with each row repeated as many
# times as its weight (dev/decisions/2026-12-17-lignes-grappes-poids-nuls.md).

rc_long <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x[vapply(x, is.numeric, logical(1))]
}

rc_se <- function(fit, ...) {
  x <- as.data.frame(table_regression(fit, ..., output = "long"))
  x$std.error[x$estimate_type == "B"]
}

test_that("a weighted clm takes CR1, one cluster per row, equal to the expanded data", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("carData")
  set.seed(3)
  d <- carData::WVS[sample(5381, 300), ]
  d$grp <- factor(sample(1:20, 300, TRUE))
  d$w <- sample(1:3, 300, TRUE)
  fit <- ordinal::clm(poverty ~ age + gender, data = d, weights = w)
  # nobs() of a clm is the sum of its weights; the clusters go by row.
  expect_equal(spicy:::.expected_cluster_length(fit), 300L)
  # The oracle: each row repeated w times, each copy in the cluster of its
  # row, and vcovCL()'s CR1 on that unweighted fit (Stata's rule for
  # frequency weights under vce(cluster)). Measured 5.7e-14 apart.
  dx <- d[rep(seq_len(nrow(d)), d$w), ]
  fx <- ordinal::clm(poverty ~ age + gender, data = dx)
  oracle <- sandwich::vcovCL(fx, cluster = dx$grp, type = "HC0", cadjust = TRUE)
  se_name <- rc_se(fit, vcov = "CR1", cluster = ~grp)
  se_vec <- rc_se(fit, vcov = "CR1", cluster = d$grp)
  expect_equal(se_name, se_vec, tolerance = 1e-12)
  se_or <- sqrt(diag(oracle))
  # The table orders the slopes before the thresholds.
  expect_equal(
    sort(se_name),
    sort(unname(se_or)),
    tolerance = 1e-8
  )
  expect_equal(
    unname(sqrt(diag(compute_model_vcov(fit, "CR1", d$grp)))),
    unname(se_or[rownames(compute_model_vcov(fit, "CR1", d$grp))]),
    tolerance = 1e-8
  )
})

rc_mroz <- function() {
  set.seed(1)
  d <- carData::Mroz
  d$lfpn <- as.integer(d$lfp == "yes")
  d$grp <- factor(sample(1:25, nrow(d), TRUE))
  d$t <- d$lwg + 3
  inn <- which(d$age > 32)
  d$lfpn[inn[1:6]] <- NA
  d$inc[inn[11:15]] <- NA
  d
}

test_that("ols, lrm and cph that dropped rows take CR0, equal to robcov() on the rows they used", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("carData")
  suppressMessages(library(rms))
  d <- rc_mroz()
  fitters <- list(
    ols = function(data, ...) {
      rms::ols(lfpn ~ age + k5 + inc, data = data, x = TRUE, y = TRUE, ...)
    },
    lrm = function(data, ...) {
      rms::lrm(lfpn ~ age + k5 + inc, data = data, x = TRUE, y = TRUE, ...)
    },
    cph = function(data, ...) {
      rms::cph(
        survival::Surv(t, lfpn) ~ age + k5 + inc,
        data = data,
        x = TRUE,
        y = TRUE,
        ...
      )
    }
  )
  rows_n <- which(stats::complete.cases(d[, c("lfpn", "age", "k5", "inc")]))
  rows_s <- intersect(rows_n, which(d$age > 32))
  for (nm in names(fitters)) {
    # Missing values only: a column name, a formula, one value per row
    # used, and one per row of the data.
    fN <- fitters[[nm]](d)
    cN <- fitters[[nm]](d[rows_n, ])
    ref <- unname(sqrt(diag(rms::robcov(cN, cluster = d$grp[rows_n])$var)))
    expect_equal(
      rc_se(fN, vcov = "CR0", cluster = "grp"),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_se(fN, vcov = "CR0", cluster = ~grp),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_se(fN, vcov = "CR0", cluster = d$grp[rows_n]),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_se(fN, vcov = "CR0", cluster = d$grp),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_long(fN, vcov = "CR0", cluster = ~grp),
      rc_long(cN, vcov = "CR0", cluster = ~grp),
      tolerance = 1e-8
    )
    # `subset` and missing values.
    fS <- fitters[[nm]](d, subset = d$age > 32)
    cS <- fitters[[nm]](d[rows_s, ])
    ref <- unname(sqrt(diag(rms::robcov(cS, cluster = d$grp[rows_s])$var)))
    expect_equal(
      rc_se(fS, vcov = "CR0", cluster = "grp"),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_se(fS, vcov = "CR0", cluster = ~grp),
      ref,
      tolerance = 1e-10
    )
    expect_equal(
      rc_se(fS, vcov = "CR0", cluster = d$grp[rows_s]),
      ref,
      tolerance = 1e-10
    )
  }
})

test_that("a Glm that dropped rows takes CR0 by name, equal to robcov() on its rows", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("carData")
  d <- rc_mroz()
  rows_n <- which(stats::complete.cases(d[, c("lfpn", "age", "k5", "inc")]))
  fN <- rms::Glm(
    lfpn ~ age + k5 + inc,
    data = d,
    family = binomial,
    x = TRUE,
    y = TRUE
  )
  cN <- rms::Glm(
    lfpn ~ age + k5 + inc,
    data = d[rows_n, ],
    family = binomial,
    x = TRUE,
    y = TRUE
  )
  ref <- unname(sqrt(diag(rms::robcov(cN, cluster = d$grp[rows_n])$var)))
  expect_equal(rc_se(fN, vcov = "CR0", cluster = ~grp), ref, tolerance = 1e-10)
  expect_equal(rc_se(fN, vcov = "CR0", cluster = d$grp), ref, tolerance = 1e-10)
  fS <- rms::Glm(
    lfpn ~ age + k5 + inc,
    data = d,
    subset = age > 32,
    family = binomial,
    x = TRUE,
    y = TRUE
  )
  rows_s <- intersect(rows_n, which(d$age > 32))
  cS <- rms::Glm(
    lfpn ~ age + k5 + inc,
    data = d[rows_s, ],
    family = binomial,
    x = TRUE,
    y = TRUE
  )
  expect_equal(
    rc_se(fS, vcov = "CR0", cluster = "grp"),
    unname(sqrt(diag(rms::robcov(cS, cluster = d$grp[rows_s])$var))),
    tolerance = 1e-10
  )
})

test_that("the rows an rms fit deleted are read from its na.action", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("carData")
  d <- rc_mroz()
  f <- rms::ols(lfpn ~ age + k5 + inc, data = d, x = TRUE, y = TRUE)
  expect_s3_class(f$na.action, "delete")
  omit <- spicy:::.fit_na_action(f)
  expect_equal(
    sort(as.integer(omit)),
    which(!stats::complete.cases(d[, c("lfpn", "age", "k5", "inc")]))
  )
})
