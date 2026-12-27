# HC0 of a polr, a clm and a multinom: the scores of the observations and
# the inverse information. The oracle is the log-likelihood of each
# observation, written here and differentiated numerically; sandwich is one
# where it counts the weights and the offset.

hc0_data <- function(n = 300L) {
  withr::with_seed(1L, {
    d <- data.frame(
      x = stats::rnorm(n),
      f = factor(sample(c("a", "b", "c"), n, TRUE)),
      o = stats::runif(n, -0.5, 0.5),
      w = sample(1:4, n, TRUE),
      id = rep(seq_len(n / 5L), 5L)
    )
    d$y <- cut(
      0.7 * d$x + 0.5 * (d$f == "b") + d$o + stats::rlogis(n),
      c(-Inf, -1, 0.3, 1.5, Inf),
      labels = 1:4,
      ordered_result = TRUE
    )
    d$m <- factor(sample(c("A", "B", "C"), n, TRUE))
    d$m[d$x > 1] <- "B"
    d
  })
}

# The sandwich of a log-likelihood by observation, `ll(theta)`.
hc0_hand <- function(ll, theta) {
  u <- numDeriv::jacobian(ll, theta)
  b <- solve(-numDeriv::hessian(function(t) sum(ll(t)), theta))
  # The scores sum to 0 at the estimates.
  expect_lt(max(abs(colSums(u))), 1e-3)
  sqrt(diag(b %*% crossprod(u) %*% b))
}

hc0_se <- function(fit) sqrt(diag(as.matrix(compute_model_vcov(fit, "HC0"))))

# Every standard error against its own: a mean would hide one.
expect_hc0 <- function(fit, ref, tolerance) {
  se <- unname(hc0_se(fit))
  expect_length(se, length(ref))
  expect_lt(max(abs(se / unname(ref) - 1)), tolerance)
}

hc0_cdf <- list(
  logit = stats::plogis,
  probit = stats::pnorm,
  cloglog = function(q) 1 - exp(-exp(q))
)

test_that("HC0 of a polr and a clm is the sandwich of their scores", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- hc0_data()
  X <- stats::model.matrix(~ x + f, d)[, -1L]
  y <- as.integer(d$y)
  i <- seq_along(y)
  for (link in names(hc0_cdf)) {
    for (case in c("plain", "offset", "weights and offset")) {
      d$W <- if (case == "weights and offset") d$w else 1
      d$O <- if (case == "plain") 0 else d$o
      fo <- if (case == "plain") y ~ x + f else y ~ x + f + offset(O)
      cl <- ordinal::clm(fo, data = d, weights = W, link = link)
      po <- MASS::polr(
        fo,
        data = d,
        weights = W,
        method = sub("logit", "logistic", link),
        Hess = TRUE,
        control = list(reltol = 1e-14)
      )
      ll <- function(t) {
        eta <- drop(X %*% t[4:6]) + d$O
        cuts <- cbind(-Inf, outer(rep(1, length(y)), t[1:3]), Inf)
        cdf <- hc0_cdf[[link]]
        d$W *
          log(cdf(cuts[cbind(i, y + 1L)] - eta) - cdf(cuts[cbind(i, y)] - eta))
      }
      ref <- hc0_hand(ll, c(cl$alpha, cl$beta))
      expect_hc0(cl, ref, 1e-3)
      expect_hc0(po, ref[c(4:6, 1:3)], 1e-3)
      if (case == "plain") {
        expect_hc0(cl, sqrt(diag(sandwich::sandwich(cl))), 1e-8)
        expect_hc0(po, sqrt(diag(sandwich::sandwich(po))), 1e-8)
      }
      # One cluster per row, without G / (G - 1).
      n <- nrow(d)
      for (fit in list(cl, po)) {
        cr1 <- compute_model_vcov(fit, "CR1", i)
        expect_hc0(fit, sqrt(diag(cr1) * (n - 1) / n), 1e-8)
      }
    }
  }
})

test_that("HC0 of a multinom counts its weights and its offset", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("sandwich", "3.1-2")
  d <- hc0_data()
  X <- stats::model.matrix(~ x + f, d)
  y <- as.integer(d$m)
  OFF <- cbind(0, d$o, -d$o)
  hand <- function(fit, w = 1, o = 0) {
    ll <- function(t) {
      eta <- cbind(0, X %*% t[1:4], X %*% t[5:8]) + o
      w * (eta[cbind(seq_along(y), y)] - log(rowSums(exp(eta))))
    }
    hc0_hand(ll, as.vector(t(stats::coef(fit))))
  }
  plain <- nnet::multinom(
    m ~ x + f,
    data = d,
    trace = FALSE,
    reltol = 1e-14,
    maxit = 500
  )
  expect_hc0(plain, hand(plain), 1e-3)
  expect_hc0(plain, sqrt(diag(sandwich::sandwich(plain))), 1e-8)
  weighted <- stats::update(plain, weights = w)
  expect_hc0(weighted, hand(weighted, w = d$w), 1e-3)
  shifted <- stats::update(plain, . ~ . + offset(OFF))
  expect_hc0(shifted, hand(shifted, o = OFF), 1e-3)
})

test_that("a row of zero weight does not move the HC0 of a polr or a multinom", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("sandwich", "3.1-2")
  d <- hc0_data()
  d$w[1:40] <- 0
  kept <- d[d$w > 0, ]
  po <- function(d) MASS::polr(y ~ x + f, data = d, weights = w, Hess = TRUE)
  mn <- function(d) {
    nnet::multinom(m ~ x + f, data = d, weights = w, trace = FALSE)
  }
  expect_hc0(po(d), hc0_se(po(kept)), 1e-3)
  expect_hc0(mn(d), hc0_se(mn(kept)), 1e-3)
  expect_error(
    table_regression(
      ordinal::clm(y ~ x + f, data = d, weights = w),
      vcov = "HC0"
    ),
    "zero weights",
    class = "spicy_unsupported_vcov"
  )
})

test_that("the rows, the AME, the change test and the note follow HC0", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich", "3.1-2")
  d <- hc0_data()
  fits <- list(
    polr = MASS::polr(y ~ x + f, data = d, Hess = TRUE),
    clm = ordinal::clm(y ~ x + f, data = d),
    multinom = nnet::multinom(m ~ x + f, data = d, trace = FALSE)
  )
  smaller <- list(
    polr = MASS::polr(y ~ x, data = d, Hess = TRUE),
    clm = ordinal::clm(y ~ x, data = d),
    multinom = nnet::multinom(m ~ x, data = d, trace = FALSE)
  )
  for (cls in names(fits)) {
    fit <- fits[[cls]]
    V <- compute_model_vcov(fit, "HC0")
    tab <- table_regression(
      fit,
      vcov = "HC0",
      show_columns = c("b", "se", "ame")
    )
    expect_match(
      attr(tab, "note"),
      "Std. errors: heteroskedasticity-robust (HC0).",
      fixed = TRUE
    )
    td <- broom::tidy(tab)
    b <- td[td$estimate_type == "B" & is.finite(td$std.error), ]
    keys <- sub(": ", ":", b$term, fixed = TRUE)
    expect_true(length(keys) > 0L && all(keys %in% rownames(V)))
    expect_equal(b$std.error, unname(sqrt(diag(V))[keys]), tolerance = 1e-10)
    ame <- td[td$estimate_type == "ame" & is.finite(td$std.error), ]
    ref <- as.data.frame(marginaleffects::avg_slopes(fit, vcov = V))
    expect_gt(nrow(ame), 0L)
    expect_equal(sort(ame$std.error), sort(ref$std.error), tolerance = 1e-6)
    # The Wald chi-square of the added coefficients.
    long <- table_regression(
      list(smaller[[cls]], fit),
      vcov = "HC0",
      nested = TRUE
    )
    added <- grep("(^|:)f[bc]$", rownames(V), value = TRUE)
    est <- nested_wald_coefs(fit)[added]
    expect_length(added, if (cls == "multinom") 4L else 2L)
    chi <- drop(est %*% solve(V[added, added], est))
    txt <- paste(utils::capture.output(print(long)), collapse = "\n")
    expect_match(txt, sprintf("%.2f (%d)", chi, length(added)), fixed = TRUE)
  }
  # The cut-points too, on the frame.
  po <- fits$polr
  thr <- as_regression_frame(po, vcov = "HC0")$info$extras$thresholds
  expect_identical(nrow(thr), 3L)
  expect_equal(thr$std_error, unname(hc0_se(po)[thr$term]), tolerance = 1e-10)
})

test_that("HC1 to HC5, CR1S, CR2 and CR3 are refused with their reason", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  d <- hc0_data()
  fits <- list(
    MASS::polr(y ~ x, data = d, Hess = TRUE),
    ordinal::clm(y ~ x, data = d),
    nnet::multinom(m ~ x, data = d, trace = FALSE)
  )
  why <- c(
    HC1 = "HC1 scales HC0 by n / (n - k)",
    HC2 = "by its leverage",
    HC3 = "by its leverage",
    HC4 = "by its leverage",
    HC5 = "by its leverage",
    CR1S = "is the scaling of a linear regression",
    CR2 = "by its leverage",
    CR3 = "by its leverage",
    CR0 = "one cluster-robust estimator for this class: CR1"
  )
  for (fit in fits) {
    for (v in names(why)) {
      cluster <- if (startsWith(v, "CR")) d$id
      for (f in list(table_regression, as_regression_frame)) {
        expect_error(
          f(fit, vcov = v, cluster = cluster),
          why[[v]],
          fixed = TRUE,
          class = "spicy_unsupported_vcov"
        )
      }
    }
  }
})

test_that("a multinom HC0 is refused on counts and on other contrasts", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- hc0_data()
  counts <- nnet::class.ind(d$m) * 2
  expect_error(
    table_regression(
      nnet::multinom(counts ~ x, data = d, trace = FALSE),
      vcov = "HC0"
    ),
    "matrix of counts, and the robust variance",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  fit <- nnet::multinom(
    m ~ x + f,
    data = d,
    trace = FALSE,
    contrasts = list(f = "contr.sum")
  )
  expect_error(
    table_regression(fit, vcov = "HC0"),
    "other contrasts than the session default"
  )
})

test_that("HC0 is not replaced where the scores do not exist", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- hc0_data()
  expect_error(
    table_regression(
      ordinal::clm(y ~ x, data = d, threshold = "symmetric"),
      vcov = "HC0"
    ),
    "could not be computed for this fit",
    class = "spicy_unsupported_vcov"
  )
})
