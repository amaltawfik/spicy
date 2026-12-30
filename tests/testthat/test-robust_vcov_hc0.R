# HC0, CR0 and CR1 of a polr, a clm and a multinom: the scores of the
# observations, or their sums by cluster, and the inverse information. The
# oracle is the log-likelihood of each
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
        # The bread of sandwich is the numerical Hessian of polr().
        expect_hc0(po, sqrt(diag(sandwich::sandwich(po))), 1e-3)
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

# CR0 against `D M D`, D the variance of the fit and M from the scores of
# `ll` summed by cluster, and CR1 = G / (G - 1) CR0, every cell.
expect_cr0 <- function(fit, ll, cluster) {
  u <- rowsum(numDeriv::jacobian(ll, hc0_theta(fit)), cluster)
  D <- unname(stats::vcov(fit))
  ref <- D %*% crossprod(u) %*% D
  V <- compute_model_vcov(fit, "CR0", cluster)
  scale <- sqrt(outer(diag(ref), diag(ref)))
  # The gap is 2e-6 at most (Windows): a numerical derivative.
  expect_lt(max(abs(unname(V) - ref) / scale), 1e-3)
  G <- length(unique(cluster))
  expect_equal(
    compute_model_vcov(fit, "CR1", cluster),
    V * G / (G - 1),
    tolerance = 1e-12
  )
}

# The coefficients in the order of vcov().
hc0_theta <- function(fit) {
  if (inherits(fit, "polr")) {
    unname(c(fit$coefficients, fit$zeta))
  } else {
    as.vector(t(stats::coef(fit)))
  }
}

test_that("CR0 of a polr, a clm and a multinom sums the scores by cluster", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("sandwich", "3.1-2")
  d <- hc0_data()
  X <- stats::model.matrix(~ x + f, d)
  y <- as.integer(d$y)
  m <- as.integer(d$m)
  i <- seq_along(y)
  plain <- function(fit) {
    sandwich::vcovCL(fit, cluster = d$id, type = "HC0", cadjust = FALSE)
  }
  for (case in c("plain", "offset", "weights and offset")) {
    d$W <- if (case == "weights and offset") d$w else 1
    d$O <- if (case == "plain") 0 else d$o
    fo <- if (case == "plain") y ~ x + f else y ~ x + f + offset(O)
    cumulative <- function(beta, cut) {
      eta <- drop(X[, -1L] %*% beta) + d$O
      cuts <- cbind(-Inf, outer(rep(1, length(y)), cut), Inf)
      p <- stats::plogis(cuts[cbind(i, y + 1L)] - eta) -
        stats::plogis(cuts[cbind(i, y)] - eta)
      d$W * log(p)
    }
    po <- MASS::polr(fo, data = d, weights = W, Hess = TRUE)
    expect_cr0(po, function(t) cumulative(t[1:3], t[4:6]), d$id)
    cl <- ordinal::clm(fo, data = d, weights = W)
    expect_cr0(cl, function(t) cumulative(t[4:6], t[1:3]), d$id)
    OFF <- cbind(0, d$O, -d$O)
    mn <- nnet::multinom(
      if (case == "plain") m ~ x + f else m ~ x + f + offset(OFF),
      data = d,
      weights = W,
      trace = FALSE
    )
    baseline <- function(t) {
      eta <- cbind(0, X %*% t[1:4], X %*% t[5:8]) + OFF
      d$W * (eta[cbind(i, m)] - log(rowSums(exp(eta))))
    }
    expect_cr0(mn, baseline, d$id)
    if (case == "plain") {
      for (fit in list(po, cl, mn)) {
        expect_equal(
          compute_model_vcov(fit, "CR0", d$id),
          plain(fit),
          tolerance = if (inherits(fit, "polr")) 1e-3 else 1e-10
        )
      }
    }
  }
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

test_that("the rows, the AME, the change test and the note follow HC0 and CR0", {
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
  notes <- c(
    HC0 = "Std. errors: heteroskedasticity-robust (HC0).",
    CR0 = "Std. errors: cluster-robust (CR0), clusters by id."
  )
  for (v in names(notes)) {
    cluster <- if (v == "CR0") ~id
    ids <- if (v == "CR0") d$id
    for (cls in names(fits)) {
      fit <- fits[[cls]]
      V <- compute_model_vcov(fit, v, ids)
      tab <- table_regression(
        fit,
        vcov = v,
        cluster = cluster,
        show_columns = c("b", "se", "p", "ame", "ame_p")
      )
      expect_match(attr(tab, "note"), notes[[v]], fixed = TRUE)
      expect_no_match(attr(tab, "note"), "Satterthwaite", fixed = TRUE)
      td <- broom::tidy(tab)
      b <- td[td$estimate_type == "B" & is.finite(td$std.error), ]
      keys <- sub(": ", ":", b$term, fixed = TRUE)
      expect_true(length(keys) > 0L && all(keys %in% rownames(V)))
      expect_equal(b$std.error, unname(sqrt(diag(V))[keys]), tolerance = 1e-10)
      ame <- td[td$estimate_type == "ame" & is.finite(td$std.error), ]
      ref <- as.data.frame(marginaleffects::avg_slopes(fit, vcov = V))
      expect_gt(nrow(ame), 0L)
      expect_equal(sort(ame$std.error), sort(ref$std.error), tolerance = 1e-6)
      # Both are tested on z.
      for (rows in list(b, ame)) {
        expect_true(all(rows$df == Inf))
        expect_equal(
          rows$p.value,
          2 * stats::pnorm(-abs(rows$estimate / rows$std.error)),
          tolerance = 1e-10
        )
      }
      # The Wald chi-square of the added coefficients.
      nested <- table_regression(
        list(smaller[[cls]], fit),
        vcov = v,
        cluster = cluster,
        nested = TRUE
      )
      added <- grep("(^|:)f[bc]$", rownames(V), value = TRUE)
      est <- nested_wald_coefs(fit)[added]
      expect_length(added, if (cls == "multinom") 4L else 2L)
      chi <- drop(est %*% solve(V[added, added], est))
      txt <- paste(utils::capture.output(print(nested)), collapse = "\n")
      expect_match(
        txt,
        sprintf("%.2f (%d)", chi, length(added)),
        fixed = TRUE
      )
    }
    # The cut-points too, on the frame.
    po <- fits$polr
    thr <- as_regression_frame(po, vcov = v, cluster = ids)
    thr <- thr$info$extras$thresholds
    expect_identical(nrow(thr), 3L)
    expect_equal(
      thr$std_error,
      unname(sqrt(diag(compute_model_vcov(po, v, ids)))[thr$term]),
      tolerance = 1e-10
    )
  }
})

test_that("the AME under CR0 are the delta method on its matrix", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("sandwich", "3.1-2")
  d <- hc0_data()
  fits <- list(
    MASS::polr(y ~ x, data = d, Hess = TRUE),
    ordinal::clm(y ~ x, data = d),
    nnet::multinom(m ~ x, data = d, trace = FALSE)
  )
  ame <- function(fit, v) {
    out <- table_regression(
      fit,
      vcov = v,
      cluster = d$id,
      show_columns = c("b", "ame", "ame_se"),
      output = "long"
    )
    out[out$estimate_type == "ame", ]
  }
  for (fit in fits) {
    a0 <- ame(fit, "CR0")
    a1 <- ame(fit, "CR1")
    expect_gte(nrow(a0), 3L)
    expect_equal(a0$std.error, a1$std.error * sqrt(59 / 60), tolerance = 1e-10)
  }
  # P(y = 4) of the polr, by hand.
  fit <- fits[[1L]]
  last <- function(t) mean(t[1L] * stats::dlogis(t[4L] - t[1L] * d$x))
  j <- numDeriv::grad(last, hc0_theta(fit))
  V <- compute_model_vcov(fit, "CR0", d$id)
  a <- ame(fit, "CR0")
  a <- a[a$outcome_level == "4", ]
  expect_identical(nrow(a), 1L)
  expect_equal(a$std.error, sqrt(drop(j %*% V %*% j)), tolerance = 1e-3)
})

test_that("CR0 without a cluster is refused as CR1 is", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("nnet")
  d <- hc0_data()
  fits <- list(
    MASS::polr(y ~ x, data = d, Hess = TRUE),
    ordinal::clm(y ~ x, data = d),
    nnet::multinom(m ~ x, data = d, trace = FALSE)
  )
  for (fit in fits) {
    said <- lapply(c("CR0", "CR1"), function(v) {
      err <- expect_error(
        table_regression(fit, vcov = v),
        class = "spicy_invalid_input"
      )
      conditionMessage(err)
    })
    expect_match(said[[1L]], "no cluster is supplied", fixed = TRUE)
    expect_identical(gsub("CR0", "CR1", said[[1L]], fixed = TRUE), said[[2L]])
  }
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
    CR3 = "by its leverage"
  )
  for (fit in fits) {
    for (v in names(why)) {
      cluster <- if (startsWith(v, "CR")) d$id
      for (f in list(table_regression, as_regression_frame)) {
        err <- expect_error(
          f(fit, vcov = v, cluster = cluster),
          why[[v]],
          fixed = TRUE,
          class = "spicy_unsupported_vcov"
        )
        expect_match(
          conditionMessage(err),
          "This class supports: classical, HC0, CR0, CR1.",
          fixed = TRUE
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
  # The message names no function that was not called.
  broken <- ordinal::clm(y ~ x, data = d)
  broken$fitted.values <- broken$fitted.values * 0.99
  expect_error(
    table_regression(broken, vcov = "HC0"),
    "The computation of the scores failed: the fitted probabilities",
    class = "spicy_unsupported_vcov"
  )
})

test_that("the robust variance of a clm counts its nominal and scale terms", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- hc0_data()
  X <- cbind(d$x)
  one <- matrix(1, nrow(d), 1L)
  none <- matrix(0, nrow(d), 0L)
  N <- stats::model.matrix(~f, d)
  y <- as.integer(d$y)
  i <- seq_along(y)
  # sandwich has scores for neither part, and gives none silently.
  hand <- function(fit, nom, scale, w, o) {
    a <- 3L * ncol(nom)
    ll <- function(t) {
      cuts <- nom %*% matrix(t[seq_len(a)], ncol(nom), 3L, byrow = TRUE)
      sigma <- if (ncol(scale)) exp(drop(scale %*% t[-seq_len(a + 1L)])) else 1
      u <- cbind(-Inf, (cuts - drop(X * t[a + 1L]) - o) / sigma, Inf)
      cdf <- hc0_cdf[[fit$link]]
      w * log(cdf(u[cbind(i, y + 1L)]) - cdf(u[cbind(i, y)]))
    }
    hc0_hand(ll, unname(c(fit$alpha, fit$beta[!is.na(fit$beta)], fit$zeta)))
  }
  for (link in names(hc0_cdf)) {
    # A location and a scale effect of one name, `x`.
    nominal <- ordinal::clm(y ~ x, nominal = ~f, data = d, link = link)
    expect_hc0(nominal, hand(nominal, N, none, 1, 0), 1e-3)
    both <- ordinal::clm(
      y ~ x + offset(o),
      nominal = ~f,
      scale = ~x,
      data = d,
      weights = w,
      link = link
    )
    expect_hc0(both, hand(both, N, X, d$w, d$o), 1e-3)
    scale <- ordinal::clm(y ~ x, scale = ~x, data = d, link = link)
    expect_hc0(scale, hand(scale, one, X, 1, 0), 1e-3)
    n <- nrow(d)
    cr1 <- compute_model_vcov(both, "CR1", i)
    expect_hc0(both, sqrt(diag(cr1) * (n - 1) / n), 1e-8)
  }
  # An effect in both formulas is freed, and NA in the location part.
  freed <- ordinal::clm(y ~ x + f, nominal = ~f, data = d)
  expect_true(anyNA(freed$beta))
  expect_hc0(
    freed,
    hc0_se(ordinal::clm(y ~ x, nominal = ~f, data = d)),
    1e-6
  )
  # Without either part, the scores are those of sandwich.
  plain <- ordinal::clm(y ~ x + f, data = d)
  expect_equal(
    .cumulative_estfun(plain),
    unname(sandwich::estfun(plain)),
    tolerance = 1e-10
  )
})

test_that("every row of a clm with nominal and scale terms is robust", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("marginaleffects")
  d <- hc0_data()
  fit <- ordinal::clm(y ~ x, nominal = ~f, scale = ~x, data = d)
  for (v in c("HC0", "CR0", "CR1")) {
    cluster <- if (v != "HC0") d$id
    V <- compute_model_vcov(fit, v, cluster)
    se <- unname(sqrt(diag(V)))
    fr <- as_regression_frame(
      fit,
      vcov = v,
      cluster = cluster,
      show_columns = "ame"
    )
    b <- fr$coefs[fr$coefs$estimate_type == "B", ]
    b <- b[!(b$is_ref %in% TRUE), ]
    # Location, non-proportional rows, cut-points, scale.
    at <- match(b$term, rownames(V))
    expect_identical(sort(at), 4:10)
    expect_equal(b$std_error, se[at], tolerance = 1e-10)
    expect_equal(b$statistic, b$estimate / b$std_error, tolerance = 1e-10)
    npo <- b[b$term != "x", ]
    expect_equal(
      npo$estimate,
      -unname(fit$alpha[npo$term]),
      tolerance = 1e-10
    )
    expect_equal(
      (npo$ci_lower + npo$ci_upper) / 2,
      npo$estimate,
      tolerance = 1e-8
    )
    ex <- fr$info$extras
    expect_equal(ex$thresholds$std_error, se[1:3], tolerance = 1e-10)
    expect_equal(ex$scale_effects$std_error, se[11L], tolerance = 1e-10)
    expect_equal(
      ex$scale_effects$ci_upper,
      unname(fit$zeta) + stats::qnorm(0.975) * se[11L],
      tolerance = 1e-10
    )
    ame <- fr$coefs[fr$coefs$estimate_type == "ame", ]
    ame <- ame[is.finite(ame$std_error), ]
    ref <- as.data.frame(
      marginaleffects::avg_slopes(fit, vcov = V, variables = c("x", "f"))
    )
    expect_identical(nrow(ame), 12L)
    expect_equal(sort(ame$std_error), sort(ref$std.error), tolerance = 1e-6)
  }
})

test_that("the Wald change test of an added scale effect reads its own row", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- hc0_data()
  small <- ordinal::clm(y ~ x, data = d)
  # The added effect has the name of a location one.
  large <- ordinal::clm(y ~ x, scale = ~x, data = d)
  V <- compute_model_vcov(large, "HC0")
  tab <- table_regression(list(small, large), vcov = "HC0", nested = TRUE)
  chi <- unname(large$zeta^2 / diag(V)[5L])
  txt <- paste(utils::capture.output(print(tab)), collapse = "\n")
  expect_match(txt, sprintf("%.2f (1)", chi), fixed = TRUE)
})

test_that("a clm whose scores are not formed here is refused", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- hc0_data()
  # The parameter of these links is estimated with the coefficients.
  for (link in c("Aranda-Ordaz", "log-gamma")) {
    # ordinal warns of its gradient on these data.
    fit <- suppressWarnings(ordinal::clm(y ~ x, data = d, link = link))
    expect_true("lambda" %in% colnames(vcov(fit)))
    for (v in c("HC0", "CR0", "CR1")) {
      expect_error(
        table_regression(fit, vcov = v, cluster = if (v != "HC0") d$id),
        "This fit supports: classical.",
        fixed = TRUE,
        class = "spicy_unsupported_vcov"
      )
    }
    expect_error(
      .cumulative_estfun(fit),
      "the link has a parameter of its own",
      fixed = TRUE
    )
  }
})

test_that("a clm is robust with an offset in its scale and other signs", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- hc0_data()
  y <- as.integer(d$y)
  i <- seq_along(y)
  # A cauchit clm feels the outer cut-points of ordinal, 1e5 and not Inf.
  cdf <- list(logit = stats::plogis, cauchit = stats::pcauchy)
  signs <- c("negative", "positive")
  for (link in names(cdf)) {
    for (sx in signs) {
      for (sn in signs) {
        fit <- ordinal::clm(
          y ~ x + offset(o),
          scale = ~ x + offset(o + w / 4),
          nominal = ~o,
          data = d,
          weights = w,
          link = link,
          control = list(sign.location = sx, sign.nominal = sn)
        )
        ll <- function(t) {
          cut <- outer(rep(1, length(y)), t[1:3])
          cut <- cut + (if (sn == "negative") -1 else 1) * outer(d$o, t[4:6])
          add <- (if (sx == "negative") -1 else 1) * d$x * t[7L] - d$o
          sigma <- exp(d$x * t[8L] + d$o + d$w / 4)
          u <- (cbind(-1e5, cut, 1e5) + add) / sigma
          p <- cdf[[link]](u[cbind(i, y + 1L)]) - cdf[[link]](u[cbind(i, y)])
          d$w * log(p)
        }
        b <- unname(coef(fit))
        expect_equal(sum(ll(b)), as.numeric(logLik(fit)), tolerance = 1e-10)
        # The gap is 7e-8 at most over the links (Windows).
        J <- numDeriv::jacobian(ll, b)
        D <- vcov(fit)
        expect_hc0(fit, sqrt(diag(D %*% crossprod(J) %*% D)), 1e-3)
        ref <- sqrt(diag(D %*% crossprod(rowsum(J, d$id)) %*% D))
        for (v in c("CR0", "CR1")) {
          cr <- sqrt(diag(compute_model_vcov(fit, v, d$id)))
          scale <- if (v == "CR1") sqrt(60 / 59) else 1
          expect_lt(max(abs(cr / (scale * ref) - 1)), 1e-3)
        }
      }
    }
  }
  # sandwich reads the probabilities ordinal stores: 1e-10 apart, where
  # infinite cut-points gave 1e-6.
  plain <- ordinal::clm(y ~ x + f, data = d, link = "cauchit")
  expect_hc0(plain, sqrt(diag(sandwich::sandwich(plain))), 1e-8)
})

test_that("a clm with structured thresholds or a loglog link is robust", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  skip_if_not_installed("numDeriv")
  d <- hc0_data()
  y <- as.integer(d$y)
  i <- seq_along(y)
  cdf <- list(logit = stats::plogis, loglog = function(q) exp(-exp(-q)))
  # The three cut-points in the parameters of each structure.
  cuts <- list(
    flexible = function(a) a,
    symmetric = function(a) a[1L] + c(-a[2L], 0, a[2L]),
    symmetric2 = function(a) c(-a, 0, a),
    equidistant = function(a) a[1L] + a[2L] * 0:2
  )
  for (thr in names(cuts)) {
    for (link in names(cdf)) {
      # A weighted fit with an offset, nominal and scale terms, and a plain.
      for (full in c(FALSE, TRUE)) {
        d$W <- if (full) d$w else 1
        d$O <- if (full) d$o else 0
        args <- list(y ~ x + offset(O), data = d, link = link, threshold = thr)
        args$weights <- d$W
        if (full) {
          args <- c(args, list(nominal = ~o, scale = ~x))
        }
        fit <- do.call(ordinal::clm, args)
        k <- length(fit$alpha) / (1L + full)
        ll <- function(t) {
          cut <- outer(rep(1, length(y)), cuts[[thr]](t[seq_len(k)]))
          sigma <- 1
          if (full) {
            cut <- cut + outer(d$o, cuts[[thr]](t[k + seq_len(k)]))
            sigma <- exp(d$x * t[2L * k + 2L])
          }
          eta <- d$x * t[k * (1L + full) + 1L] + d$O
          u <- cbind(-Inf, (cut - eta) / sigma, Inf)
          p <- cdf[[link]]
          d$W * log(p(u[cbind(i, y + 1L)]) - p(u[cbind(i, y)]))
        }
        b <- unname(coef(fit))
        expect_equal(sum(ll(b)), as.numeric(logLik(fit)), tolerance = 1e-10)
        # The bread is the variance of the fit; the gap is 8e-9 at most.
        J <- numDeriv::jacobian(ll, b)
        D <- vcov(fit)
        expect_hc0(fit, sqrt(diag(D %*% crossprod(J) %*% D)), 1e-3)
        ref <- sqrt(diag(D %*% crossprod(rowsum(J, d$id)) %*% D))
        for (v in c("CR0", "CR1")) {
          cr <- sqrt(diag(compute_model_vcov(fit, v, d$id)))
          scale <- if (v == "CR1") sqrt(60 / 59) else 1
          expect_lt(max(abs(cr / (scale * ref) - 1)), 1e-3)
        }
      }
    }
  }
  tab <- table_regression(fit, vcov = "HC0")
  expect_match(
    attr(tab, "note"),
    "heteroskedasticity-robust (HC0)",
    fixed = TRUE
  )
})

test_that("an aliased scale effect leaves the others robust", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- hc0_data()
  d$x2 <- 2 * d$x
  fit <- ordinal::clm(y ~ f, scale = ~ x + x2, data = d)
  expect_true(is.na(fit$zeta[["x2"]]))
  sc <- as_regression_frame(fit, vcov = "HC0")$info$extras$scale_effects
  expect_equal(
    sc$std_error,
    c(utils::tail(unname(hc0_se(fit)), 1L), NA),
    tolerance = 1e-10
  )
})
