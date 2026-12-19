# nnet::multinom pseudo-R^2 fit statistics. The null model is
# intercept-only, whose log-likelihood is the closed-form multinomial
# log-likelihood of the marginal category frequencies (shared with the
# ordinal path). Oracle: an actual intercept-only refit.

.mn_soc <- function() {
  d <- sochealth
  d$education <- factor(
    as.character(d$education),
    levels = c("Lower secondary", "Upper secondary", "Tertiary")
  )
  d
}


test_that("McFadden and Nagelkerke match an intercept-only refit", {
  skip_if_not_installed("nnet")
  d <- .mn_soc()
  fit <- nnet::multinom(
    employment_status ~ age + sex + education,
    data = d,
    trace = FALSE
  )
  cc <- stats::complete.cases(
    d[, c("employment_status", "age", "sex", "education")]
  )
  fit0 <- nnet::multinom(employment_status ~ 1, data = d[cc, ], trace = FALSE)
  ll1 <- as.numeric(stats::logLik(fit))
  ll0 <- as.numeric(stats::logLik(fit0))
  n <- sum(cc)

  fr <- as_regression_frame(fit)
  expect_equal(
    fr$info$fit_stats$pseudo_r2_mcfadden,
    1 - ll1 / ll0,
    tolerance = 1e-8
  )
  cox_snell <- 1 - exp((ll0 - ll1) * 2 / n)
  upper <- 1 - exp(ll0 * 2 / n)
  expect_equal(
    fr$info$fit_stats$pseudo_r2_nagelkerke,
    cox_snell / upper,
    tolerance = 1e-8
  )
  # The closed-form null log-likelihood is the marginal-frequency one.
  expect_equal(spicy:::.ordinal_null_loglik(fit), ll0, tolerance = 1e-8)
})


test_that("the pseudo-R2 rows are class-aware defaults, not silent drops", {
  skip_if_not_installed("nnet")
  d <- .mn_soc()
  fit <- nnet::multinom(employment_status ~ age, data = d, trace = FALSE)
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "R² (McFadden)", fixed = TRUE)
  expect_false(grepl("Nagelkerke", out, fixed = TRUE))
  # Explicitly requested, the tokens render (they were silently dropped).
  out2 <- paste(
    capture.output(print(
      table_regression(
        fit,
        show_fit_stats = c("nobs", "pseudo_r2_mcfadden", "pseudo_r2_nagelkerke")
      )
    )),
    collapse = "\n"
  )
  expect_match(out2, "R² (McFadden)", fixed = TRUE)
  expect_match(out2, "R² (Nagelkerke)", fixed = TRUE)
})


test_that("a weighted multinom fit keeps the closed form exact", {
  skip_if_not_installed("nnet")
  d <- .mn_soc()
  cc <- stats::complete.cases(d[, c("employment_status", "age")])
  d2 <- d[cc, ]
  set.seed(4)
  d2$w <- sample(1:3, nrow(d2), replace = TRUE)
  fit <- nnet::multinom(
    employment_status ~ age,
    data = d2,
    weights = w,
    trace = FALSE
  )
  fit0 <- nnet::multinom(
    employment_status ~ 1,
    data = d2,
    weights = w,
    trace = FALSE
  )
  expect_equal(
    spicy:::.ordinal_null_loglik(fit),
    as.numeric(stats::logLik(fit0)),
    tolerance = 1e-6
  )
})


# ---- The null model of .multinom_null_loglik() ----------------------------
#
# A matrix of counts, an offset, `censored = TRUE`: three fits whose null
# model is not the marginal frequencies of a factor. Every tolerance below
# compares two optimizations, each stopped by nnet at a relative change of
# 1e-8 of its deviance, and the gaps in the comments were measured on
# Windows with nnet 7.3-21 (2026-12-19).

.mn_housing <- function() {
  long <- MASS::housing
  wide <- stats::reshape(
    long,
    idvar = c("Infl", "Type", "Cont"),
    timevar = "Sat",
    direction = "wide"
  )
  names(wide) <- sub("Freq.", "", names(wide), fixed = TRUE)
  list(long = long, wide = wide)
}


test_that("a matrix of counts has the pseudo-R2 of its counts as weights", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  h <- .mn_housing()
  fit <- nnet::multinom(
    cbind(Low, Medium, High) ~ Infl + Type,
    data = h$wide,
    trace = FALSE
  )
  twin <- nnet::multinom(
    Sat ~ Infl + Type,
    data = h$long,
    weights = Freq,
    trace = FALSE
  )
  fr <- as_regression_frame(fit)
  st <- fr$info$fit_stats
  st_twin <- as_regression_frame(twin)$info$fit_stats
  # Relative gaps measured: 2.5e-15 for both.
  expect_equal(
    st$pseudo_r2_mcfadden,
    st_twin$pseudo_r2_mcfadden,
    tolerance = 1e-6
  )
  expect_equal(
    st$pseudo_r2_nagelkerke,
    st_twin$pseudo_r2_nagelkerke,
    tolerance = 1e-6
  )
  # The intercepts alone, refitted on the counts: 2.5e-15.
  fit0 <- nnet::multinom(
    cbind(Low, Medium, High) ~ 1,
    data = h$wide,
    trace = FALSE
  )
  expect_equal(
    st$pseudo_r2_mcfadden,
    1 - as.numeric(stats::logLik(fit)) / as.numeric(stats::logLik(fit0)),
    tolerance = 1e-6
  )
  # Read as a vector of categories, the matrix gave -5.95 and -19.0.
  expect_gt(st$pseudo_r2_mcfadden, 0)
  expect_lt(st$pseudo_r2_mcfadden, 1)
  expect_gt(st$pseudo_r2_nagelkerke, 0)
  expect_lt(st$pseudo_r2_nagelkerke, 1)

  # The categories are the columns, the first one the reference.
  expect_identical(fr$info$extras$response_levels, c("Low", "Medium", "High"))
  expect_identical(fr$info$extras$reference_outcome, "Low")
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "Reference outcome: Low.", fixed = TRUE)
})


test_that("the prior weights of a matrix of counts multiply the counts", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  h <- .mn_housing()
  wide <- h$wide
  long <- h$long
  # Rows of zero weight included: they are not observations.
  wide$k <- rep(c(1, 2, 0, 3, 1), length.out = nrow(wide))
  long$k <- wide$k[match(
    interaction(long$Infl, long$Type, long$Cont),
    interaction(wide$Infl, wide$Type, wide$Cont)
  )]
  fit <- nnet::multinom(
    cbind(Low, Medium, High) ~ Infl + Type,
    data = wide,
    weights = k,
    trace = FALSE
  )
  twin <- nnet::multinom(
    Sat ~ Infl + Type,
    data = long,
    weights = Freq * k,
    trace = FALSE
  )
  st <- as_regression_frame(fit)$info$fit_stats
  st_twin <- as_regression_frame(twin)$info$fit_stats
  # Relative gaps measured: 5.1e-15 and 3.7e-15.
  expect_equal(
    st$pseudo_r2_mcfadden,
    st_twin$pseudo_r2_mcfadden,
    tolerance = 1e-6
  )
  expect_equal(
    st$pseudo_r2_nagelkerke,
    st_twin$pseudo_r2_nagelkerke,
    tolerance = 1e-6
  )
  expect_identical(st$nobs, sum(wide$k > 0))
})


test_that("a two-column matrix and a matrix without names name their reference", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  h <- .mn_housing()
  wide <- h$wide
  long <- h$long
  wide$Other <- wide$Medium + wide$High
  fit2 <- nnet::multinom(
    cbind(Low, Other) ~ Infl + Type,
    data = wide,
    trace = FALSE
  )
  long$two <- factor(
    ifelse(long$Sat == "Low", "Low", "Other"),
    levels = c("Low", "Other")
  )
  twin2 <- nnet::multinom(
    two ~ Infl + Type,
    data = long,
    weights = Freq,
    trace = FALSE
  )
  fr2 <- as_regression_frame(fit2)
  st_twin <- as_regression_frame(twin2)$info$fit_stats
  # Relative gap measured: 0.
  expect_equal(
    fr2$info$fit_stats$pseudo_r2_mcfadden,
    st_twin$pseudo_r2_mcfadden,
    tolerance = 1e-6
  )
  expect_identical(fr2$info$extras$response_levels, c("Low", "Other"))
  expect_identical(fr2$info$extras$reference_outcome, "Low")
  out <- paste(capture.output(print(table_regression(fit2))), collapse = "\n")
  expect_match(out, "Reference outcome: Low.", fixed = TRUE)

  # Without names nnet numbers the columns, and the first is the reference.
  counts <- unname(as.matrix(wide[, c("Low", "Medium", "High")]))
  fit_n <- nnet::multinom(counts ~ Infl + Type, data = wide, trace = FALSE)
  fit_named <- nnet::multinom(
    cbind(Low, Medium, High) ~ Infl + Type,
    data = wide,
    trace = FALSE
  )
  fr_n <- as_regression_frame(fit_n)
  expect_identical(fr_n$info$extras$response_levels, c("1", "2", "3"))
  expect_identical(fr_n$info$extras$reference_outcome, "1")
  expect_equal(
    fr_n$info$fit_stats$pseudo_r2_mcfadden,
    as_regression_frame(fit_named)$info$fit_stats$pseudo_r2_mcfadden,
    tolerance = 1e-6
  )
})


test_that("the null model of a multinom fit keeps the offset", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  set.seed(5)
  d <- data.frame(x = stats::rnorm(200), lo = stats::rnorm(200, sd = 0.5))
  d$y2 <- factor(
    stats::rbinom(200, 1, stats::plogis(0.3 + 0.7 * d$x + d$lo)),
    labels = c("no", "yes")
  )
  fit <- nnet::multinom(y2 ~ x + offset(lo), data = d, trace = FALSE)
  # The same model as a glm, whose null deviance keeps the offset.
  g <- stats::glm(y2 ~ x + offset(lo), data = d, family = stats::binomial())
  st <- as_regression_frame(fit)$info$fit_stats
  st_g <- as_regression_frame(g)$info$fit_stats
  # Relative gaps measured: 7.9e-9 and 7.4e-9, the distance between the
  # optimum of nnet and that of glm.
  expect_equal(
    st$pseudo_r2_mcfadden,
    st_g$pseudo_r2_mcfadden,
    tolerance = 1e-5
  )
  expect_equal(
    st$pseudo_r2_nagelkerke,
    st_g$pseudo_r2_nagelkerke,
    tolerance = 1e-5
  )
  # The marginal frequencies, which leave the offset out, give 0.105 for
  # 0.078.
  tot <- as.numeric(table(d$y2))
  without <- 1 -
    as.numeric(stats::logLik(fit)) / sum(tot * log(tot / sum(tot)))
  expect_gt(abs(st$pseudo_r2_mcfadden - without), 0.02)

  # Three categories and a matrix of offsets, one column per category. The
  # oracle maximizes the likelihood of the two intercepts by hand.
  set.seed(6)
  d$om <- cbind(0, d$lo, -d$lo)
  eta <- cbind(0, 0.4 + 0.8 * d$x, -0.3 - 0.5 * d$x) + d$om
  pr <- exp(eta) / rowSums(exp(eta))
  d$y3 <- factor(
    c("a", "b", "c")[apply(pr, 1L, function(p) sample(3L, 1L, prob = p))]
  )
  fit3 <- nnet::multinom(y3 ~ x + offset(om), data = d, trace = FALSE)
  yi <- as.integer(d$y3)
  neg_loglik <- function(a) {
    e <- cbind(rep(0, nrow(d)), a[1L], a[2L]) + d$om
    -sum(e[cbind(seq_along(yi), yi)] - log(rowSums(exp(e))))
  }
  ll0 <- -stats::optim(
    c(0, 0),
    neg_loglik,
    method = "BFGS",
    control = list(reltol = 1e-14, maxit = 1000)
  )$value
  # Relative gaps measured: 4.7e-11 on the null log-likelihood, 5.2e-10 on
  # the pseudo-R2.
  expect_equal(spicy:::.multinom_null_loglik(fit3), ll0, tolerance = 1e-6)
  expect_equal(
    as_regression_frame(fit3)$info$fit_stats$pseudo_r2_mcfadden,
    1 - as.numeric(stats::logLik(fit3)) / ll0,
    tolerance = 1e-5
  )
})


test_that("a censored multinom fit has the null model of its candidate classes", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  set.seed(11)
  n <- 300
  x <- stats::rnorm(n)
  eta <- cbind(0, 0.4 + 0.8 * x, -0.3 - 0.5 * x)
  pr <- exp(eta) / rowSums(exp(eta))
  cls <- apply(pr, 1L, function(p) sample(3L, 1L, prob = p))
  # One row per case, a one for each class it may belong to: a third of
  # the cases are known up to two classes.
  cand <- matrix(0, n, 3L, dimnames = list(NULL, c("a", "b", "c")))
  cand[cbind(seq_len(n), cls)] <- 1
  for (r in sample(n, 100L)) {
    cand[r, sample(setdiff(1:3, cls[r]), 1L)] <- 1
  }
  d <- data.frame(x = x, w = rep(c(1, 2, 1, 3), length.out = n))
  null_by_hand <- function(w) {
    neg_loglik <- function(a) {
      q <- exp(c(0, a))
      -sum(w * log(cand %*% (q / sum(q))))
    }
    -stats::optim(
      c(0, 0),
      neg_loglik,
      method = "BFGS",
      control = list(reltol = 1e-14, maxit = 1000)
    )$value
  }

  fit <- nnet::multinom(cand ~ x, data = d, censored = TRUE, trace = FALSE)
  fr <- as_regression_frame(fit)
  ll0 <- null_by_hand(rep(1, n))
  # Relative gaps measured: 6.8e-11 on the null log-likelihood, 7.8e-10 on
  # the pseudo-R2. The marginal frequencies gave 0.63 for 0.08.
  expect_equal(spicy:::.multinom_null_loglik(fit), ll0, tolerance = 1e-6)
  expect_equal(
    fr$info$fit_stats$pseudo_r2_mcfadden,
    1 - as.numeric(stats::logLik(fit)) / ll0,
    tolerance = 1e-5
  )
  expect_identical(fr$info$extras$reference_outcome, "a")

  # With prior weights: 1.7e-12 on the null log-likelihood.
  fit_w <- nnet::multinom(
    cand ~ x,
    data = d,
    weights = w,
    censored = TRUE,
    trace = FALSE
  )
  expect_equal(
    spicy:::.multinom_null_loglik(fit_w),
    null_by_hand(d$w),
    tolerance = 1e-6
  )
})


test_that("the null model of a multinom fit is read on the fit, not on data read again", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  # The Hessian is kept: nnet reads nothing again for the standard errors.
  d <- MASS::housing
  fit <- nnet::multinom(
    Sat ~ Infl + Type,
    data = d,
    weights = Freq,
    Hess = TRUE,
    trace = FALSE
  )
  tot <- tapply(d$Freq, d$Sat, sum)
  ll0 <- sum(tot * log(tot / sum(tot)))
  expect_equal(spicy:::.multinom_null_loglik(fit), ll0, tolerance = 1e-10)
  # Rows dropped since the fit: the null model is that of the fit.
  d <- d[d$Cont == "Low", ]
  expect_equal(spicy:::.multinom_null_loglik(fit), ll0, tolerance = 1e-10)
  expect_equal(
    as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden,
    1 - as.numeric(stats::logLik(fit)) / ll0,
    tolerance = 1e-10
  )

  # An offset is read in the data: when they are no longer those of the
  # fit, the null model is not computed. (nnet 7.3-21 stops on `Hess =
  # TRUE` with an offset, so this fit keeps no Hessian.)
  set.seed(5)
  d2 <- data.frame(x = stats::rnorm(200), lo = stats::rnorm(200, sd = 0.5))
  d2$y <- factor(
    stats::rbinom(200, 1, stats::plogis(0.3 + 0.7 * d2$x + d2$lo)),
    labels = c("no", "yes")
  )
  fit_o <- nnet::multinom(y ~ x + offset(lo), data = d2, trace = FALSE)
  expect_true(is.finite(spicy:::.multinom_null_loglik(fit_o)))
  d2 <- d2[order(d2$x), ]
  expect_true(is.na(spicy:::.multinom_null_loglik(fit_o)))
})
