# ---------------------------------------------------------------------------
# The marginal and conditional R^2 of a mixed model, by family.
#
# The expected values are written from the article (Nakagawa, Johnson &
# Schielzeth 2017) and from the parameters of the fit: the variance of the
# fixed part, that of the random part, and ln(1 + Var(y) / E(y)^2) at the
# mean of the null model, the two moments being summed over the probability
# mass function. They do not come from another package. On 2026-12-23 they
# were also those of performance 0.20.0 with insight 1.8.0 (gap under
# 1e-13), except where a test below says why they differ.
# ---------------------------------------------------------------------------

.nkf_data <- function() {
  withr::local_seed(7)
  n <- 400
  d <- data.frame(g = factor(rep(1:20, each = 20)), x = stats::rnorm(n))
  d$eta <- 0.8 + 0.4 * d$x + stats::rnorm(20, sd = 0.5)[d$g]
  mu <- exp(d$eta)
  zero <- stats::rbinom(n, 1, 0.25) == 1
  d$pois <- stats::rpois(n, mu)
  d$nb <- stats::rnbinom(n, mu = mu, size = 2)
  d$gam <- stats::rgamma(n, 4, 4 / mu)
  d$pois_pos <- pmax(d$pois, 1)
  d$nb_pos <- pmax(d$nb, 1)
  d$pois_zero <- ifelse(zero, 0, d$pois)
  d$nb_zero <- ifelse(zero, 0, d$nb)
  d$nb_hurdle <- ifelse(zero, 0, d$nb_pos)
  d$gam_zero <- ifelse(zero, 0, d$gam)
  d$num <- d$eta + stats::rt(n, 6)
  d
}

.nkf_fit <- function(y, family, d, ...) {
  f <- stats::as.formula(paste(y, "~ x + (1 | g)"), env = parent.frame())
  suppressWarnings(glmmTMB::glmmTMB(f, data = d, family = family, ...))
}

# ln(1 + Var / E^2) of a discrete distribution given as probabilities of
# 0, 1, 2, ...
.nkf_log_cv2 <- function(prob) {
  y <- seq_along(prob) - 1
  prob <- prob / sum(prob)
  m <- sum(y * prob)
  log(sum(y^2 * prob) / m^2)
}

# The two R^2 with a distribution variance `var_d`, by hand.
.nkf_by_hand <- function(fit, var_d) {
  b <- glmmTMB::fixef(fit)$cond
  var_f <- stats::var(drop(stats::model.matrix(~x, fit$frame) %*% b))
  var_g <- as.numeric(glmmTMB::VarCorr(fit)$cond$g)
  c(
    marginal = var_f / (var_f + var_g + var_d),
    conditional = (var_f + var_g) / (var_f + var_g + var_d)
  )
}

# The mean of the null model, before inflation and truncation: eq. 5.8.
.nkf_null <- function(y, family, d, ...) {
  f <- stats::as.formula(paste(y, "~ 1 + (1 | g)"), env = parent.frame())
  null <- suppressWarnings(
    glmmTMB::glmmTMB(f, data = d, family = family, ...)
  )
  list(
    fit = null,
    mean = exp(
      glmmTMB::fixef(null)$cond[[1L]] +
        as.numeric(glmmTMB::VarCorr(null)$cond$g) / 2
    ),
    zero = stats::plogis(sum(glmmTMB::fixef(null)$zi))
  )
}

test_that("the R^2 of the count families is that of their distribution", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  y <- 0:2000
  check <- function(name, response, family, prob) {
    fit <- .nkf_fit(response, family, d)
    m <- .nkf_null(response, family, d)$mean
    expect_equal(
      unlist(.nakagawa_r2(fit)),
      .nkf_by_hand(fit, .nkf_log_cv2(prob(m, fit))),
      tolerance = 1e-4,
      info = name
    )
  }
  s <- stats::sigma
  check("nbinom1", "nb", glmmTMB::nbinom1(), function(m, fit) {
    stats::dnbinom(y, mu = m, size = m / s(fit))
  })
  check("nbinom2", "nb", glmmTMB::nbinom2(), function(m, fit) {
    stats::dnbinom(y, mu = m, size = s(fit))
  })
  # Generalized Poisson of mean m and variance phi m.
  check("genpois", "pois", glmmTMB::genpois(), function(m, fit) {
    theta <- m / sqrt(s(fit))
    lambda <- 1 - 1 / sqrt(s(fit))
    v <- theta + lambda * y
    p <- ifelse(
      v > 0,
      exp(log(theta) + (y - 1) * log(pmax(v, 1e-300)) - v - lgamma(y + 1)),
      0
    )
    # Every probability past the support of an underdispersed fit is 0.
    p * (cumsum(v <= 0) == 0)
  })
  check(
    "truncated_poisson",
    "pois_pos",
    glmmTMB::truncated_poisson(),
    function(m, fit) stats::dpois(y, m) * (y > 0)
  )
  check(
    "truncated_nbinom2",
    "nb_pos",
    glmmTMB::truncated_nbinom2(),
    function(m, fit) stats::dnbinom(y, mu = m, size = s(fit)) * (y > 0)
  )
  check(
    "truncated_nbinom1",
    "nb_pos",
    glmmTMB::truncated_nbinom1(),
    function(m, fit) stats::dnbinom(y, mu = m, size = m / s(fit)) * (y > 0)
  )
})

test_that("a Conway-Maxwell Poisson fit takes the variance at its mean", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  d <- d[1:200, ]
  d$g <- factor(d$g)
  fit <- .nkf_fit("pois", glmmTMB::compois(), d)
  m <- .nkf_null("pois", glmmTMB::compois(), d)$mean
  # P(y) proportional to (r^y / y!)^nu, with nu = 1 / phi, and r such that
  # the mean is m.
  y <- 0:500
  prob <- function(log_r) {
    p <- (y * log_r - lgamma(y + 1)) / stats::sigma(fit)
    p <- exp(p - max(p))
    p / sum(p)
  }
  log_r <- stats::uniroot(
    function(l) sum(y * prob(l)) - m,
    c(-3, 5),
    tol = 1e-12
  )$root
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    .nkf_by_hand(fit, .nkf_log_cv2(prob(log_r))),
    tolerance = 1e-4
  )
})

test_that("the second parameter of nbinom12 is read on its own scale", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB", "1.1.11")
  d <- .nkf_data()
  fit <- .nkf_fit("nb", glmmTMB::nbinom12(), d)
  null <- .nkf_null("nb", glmmTMB::nbinom12(), d)
  m <- null$mean
  # Var(y) = m (1 + phi + m / psi), psi being kept as its logarithm.
  # insight 1.8.0 divides by the logarithm.
  psi <- exp(fit$fit$par[["psi"]])
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    .nkf_by_hand(fit, log1p((1 + stats::sigma(fit)) / m + 1 / psi)),
    tolerance = 1e-3
  )
  # The data are nbinom2: the R^2 of the two fits are close.
  nb2 <- .nkf_fit("nb", glmmTMB::nbinom2(), d)
  expect_equal(
    .nakagawa_r2(fit)$conditional,
    .nakagawa_r2(nb2)$conditional,
    tolerance = 0.1
  )
})

test_that("zero inflation and hurdles count the zeros in the two moments", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  y <- 0:2000
  check <- function(name, response, family, prob) {
    fit <- .nkf_fit(response, family, d, ziformula = ~1)
    null <- .nkf_null(response, family, d, ziformula = ~1)
    p <- prob(null$mean, fit)
    p <- (1 - null$zero) * p / sum(p) + null$zero * (y == 0)
    expect_equal(
      unlist(.nakagawa_r2(fit)),
      .nkf_by_hand(fit, .nkf_log_cv2(p)),
      tolerance = 1e-4,
      info = name
    )
  }
  check("zip", "pois_zero", stats::poisson(), function(m, fit) {
    stats::dpois(y, m)
  })
  check("zinb2", "nb_zero", glmmTMB::nbinom2(), function(m, fit) {
    stats::dnbinom(y, mu = m, size = stats::sigma(fit))
  })
  check("hurdle", "nb_hurdle", glmmTMB::truncated_nbinom2(), function(m, fit) {
    stats::dnbinom(y, mu = m, size = stats::sigma(fit)) * (y > 0)
  })
  # A zero-inflated Gamma: E(y) = (1 - p) m, E(y^2) = (1 - p) m^2 (1 + cv^2).
  # insight 1.8.0 leaves the zeros out.
  fit <- .nkf_fit("gam_zero", glmmTMB::ziGamma("log"), d, ziformula = ~1)
  p <- mean(d$gam_zero == 0)
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    .nkf_by_hand(fit, log((1 + stats::sigma(fit)^2) / (1 - p))),
    tolerance = 1e-4
  )
  # The latent variance of a binomial says nothing of the extra zeros.
  d$bin <- as.integer(d$pois_zero > 1)
  bin <- .nkf_fit("bin", stats::binomial(), d, ziformula = ~1)
  expect_identical(.nakagawa_r2(bin), .nakagawa_na())
})

test_that("the R^2 of the continuous families is that of the unit of the response", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  d$num10 <- 10 * d$num
  d$gam10 <- 10 * d$gam
  d$zero10 <- 10 * d$gam_zero
  s <- stats::sigma
  both <- function(name, y, y10, family, var_d) {
    fit <- .nkf_fit(y, family, d)
    r2 <- unlist(.nakagawa_r2(fit))
    m <- .nkf_null(y, family, d)$mean
    expect_equal(r2, .nkf_by_hand(fit, var_d(fit, m)), tolerance = 1e-4)
    expect_equal(
      unlist(.nakagawa_r2(.nkf_fit(y10, family, d))),
      r2,
      tolerance = 1e-3,
      info = name
    )
  }
  both("gaussian", "num", "num10", stats::gaussian(), function(fit, m) {
    s(fit)^2
  })
  # The variance of a t is nu / (nu - 2) times its squared scale. insight
  # 1.8.0 takes the scale for the variance: its R^2 is another for 10 y.
  both("t", "num", "num10", glmmTMB::t_family(), function(fit, m) {
    nu <- glmmTMB::family_params(fit)[[1L]]
    s(fit)^2 * nu / (nu - 2)
  })
  both("Gamma", "gam", "gam10", stats::Gamma("log"), function(fit, m) {
    log1p(s(fit)^2)
  })
  both("lognormal", "gam", "gam10", glmmTMB::lognormal(), function(fit, m) {
    log1p(s(fit)^2 / m^2)
  })
  both("tweedie", "gam_zero", "zero10", glmmTMB::tweedie(), function(fit, m) {
    log1p(s(fit) * m^glmmTMB::family_params(fit)[[1L]] / m^2)
  })
})

test_that("a t fit without a finite variance has no R^2", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  fit <- .nkf_fit("num", glmmTMB::t_family(), .nkf_data())
  s2 <- stats::sigma(fit)^2
  local_mocked_bindings(family_params = function(...) 2, .package = "glmmTMB")
  expect_identical(.t_variance(fit, s2), NA_real_)
  expect_identical(.nakagawa_r2(fit), .nakagawa_na())
})

test_that("a residual variance off the scale of the link leaves the R^2 empty", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  withr::local_seed(3)
  n <- 600
  d <- data.frame(g = factor(rep(1:30, each = 20)), x = stats::runif(n))
  mu <- exp(1 + 0.3 * d$x + stats::rnorm(30, sd = 0.3)[d$g])
  d$gam <- stats::rgamma(n, 6, 6 / mu)
  d$nb <- stats::rnbinom(n, mu = mu, size = 2)
  # sigma^2 is on the scale of the response and the two other variances on
  # that of the link: 0.14.1 showed an R^2 and an ICC that changed with the
  # unit of the response.
  f <- gam ~ x + (1 | g)
  fits <- list(
    gaussian_log = suppressWarnings(
      lme4::glmer(f, d, family = stats::gaussian("log"))
    ),
    gamma_identity = suppressWarnings(
      lme4::glmer(f, d, family = stats::Gamma("identity"))
    ),
    gaussian_log_tmb = .nkf_fit("gam", stats::gaussian("log"), d),
    gamma_inverse_tmb = .nkf_fit("gam", stats::Gamma("inverse"), d),
    nbinom2_sqrt_tmb = .nkf_fit("nb", glmmTMB::nbinom2("sqrt"), d)
  )
  for (nm in names(fits)) {
    info <- suppressWarnings(as_regression_frame(fits[[nm]]))$info
    expect_true(is.na(info$fit_stats$r2_marginal), info = nm)
    expect_true(is.na(info$fit_stats$r2_conditional), info = nm)
    icc <- info$random_effects$icc
    expect_true(is.null(icc) || is.na(icc), info = nm)
  }
  # The Gamma with a log link keeps the same values in both engines.
  expect_equal(
    .nakagawa_r2(suppressWarnings(
      lme4::glmer(f, d, family = stats::Gamma("log"))
    ))$marginal,
    .nakagawa_r2(.nkf_fit("gam", stats::Gamma("log"), d))$marginal,
    tolerance = 0.02
  )
})

test_that("a Poisson model with a square-root link has a variance of 1 / 4", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  fit <- .nkf_fit("pois", stats::poisson("sqrt"), d)
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    .nkf_by_hand(fit, 0.25),
    tolerance = 1e-8
  )
})


# ---- The random part ----------------------------------------------------

test_that("one level per row is overdispersion, out of the conditional R^2", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  withr::local_seed(5)
  n <- 300
  d <- data.frame(
    g = factor(rep(1:15, each = 20)),
    x = stats::rnorm(n),
    row = factor(seq_len(n))
  )
  eta <- 0.8 +
    0.4 * d$x +
    stats::rnorm(15, sd = 0.5)[d$g] +
    stats::rnorm(n, sd = 0.6)
  d$y <- stats::rpois(n, exp(eta))
  d$k <- stats::rbinom(n, 10, stats::plogis(eta - 1))
  f <- y ~ x + (1 | g) + (1 | row)
  fit <- suppressWarnings(lme4::glmer(f, d, family = stats::poisson()))
  null <- suppressWarnings(
    lme4::glmer(y ~ 1 + (1 | g) + (1 | row), d, family = stats::poisson())
  )
  # Nakagawa et al. (2017), p. 3 and eq. 5.8: the variance of the rows is
  # a part of the observation-level variance and of the mean count.
  v <- function(fit) vapply(lme4::VarCorr(fit), as.numeric, numeric(1))
  var_f <- stats::var(d$x * lme4::fixef(fit)[["x"]])
  mean_count <- exp(lme4::fixef(null)[[1L]] + sum(v(null)) / 2)
  total <- var_f + sum(v(fit)) + log1p(1 / mean_count)
  r2 <- .nakagawa_r2(fit)
  expect_equal(r2$marginal, var_f / total, tolerance = 1e-5)
  expect_equal(
    r2$conditional,
    (var_f + v(fit)[["g"]]) / total,
    tolerance = 1e-5
  )
  expect_equal(
    unlist(.nakagawa_r2(glmmTMB::glmmTMB(f, d, family = stats::poisson()))),
    unlist(r2),
    tolerance = 1e-3
  )
  # A binomial model of counts.
  bin <- suppressWarnings(lme4::glmer(
    cbind(k, 10 - k) ~ x + (1 | g) + (1 | row),
    d,
    family = stats::binomial()
  ))
  var_f <- stats::var(d$x * lme4::fixef(bin)[["x"]]) * (n - 1) / n
  var_f <- var_f * 10 * n / (10 * n - 1) # over the 10 trials of each row
  total <- var_f + sum(v(bin)) + pi^2 / 3
  expect_equal(
    unlist(.nakagawa_r2(bin), use.names = FALSE),
    c(var_f, var_f + v(bin)[["g"]]) / total,
    tolerance = 1e-8
  )
})

test_that("the R^2 does not move with the origin of a random-slope variable", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  withr::local_seed(7)
  n <- 600
  d <- data.frame(g = factor(rep(1:30, each = 20)), x = stats::rnorm(n))
  u <- MASS::mvrnorm(30, c(0, 0), matrix(c(0.3, 0.05, 0.05, 0.1), 2))
  d$y <- stats::rpois(n, exp(1 + 0.3 * d$x + u[d$g, 1] + u[d$g, 2] * d$x))
  d$x5 <- d$x + 5
  # The same model: 0.14.1 gave 0.51 and 0.78 for the conditional R^2.
  fit <- glmmTMB::glmmTMB(y ~ x + (x | g), d, family = stats::poisson())
  moved <- glmmTMB::glmmTMB(y ~ x5 + (x5 | g), d, family = stats::poisson())
  expect_equal(
    as.numeric(stats::logLik(fit)),
    as.numeric(stats::logLik(moved)),
    tolerance = 1e-6
  )
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    unlist(.nakagawa_r2(moved)),
    tolerance = 1e-3
  )
  # By hand: the variance of the random part is its mean over the rows
  # (Johnson 2014), in the model and in the null.
  mean_variance <- function(fit) {
    Z <- cbind(1, d$x)
    W <- glmmTMB::VarCorr(fit)$cond$g
    mean(diag(Z %*% W[1:2, 1:2] %*% t(Z)))
  }
  null <- glmmTMB::glmmTMB(y ~ 1 + (x | g), d, family = stats::poisson())
  mean_count <- exp(glmmTMB::fixef(null)$cond[[1L]] + mean_variance(null) / 2)
  var_f <- stats::var(d$x * glmmTMB::fixef(fit)$cond[["x"]])
  total <- var_f + mean_variance(fit) + log1p(1 / mean_count)
  expect_equal(
    unlist(.nakagawa_r2(fit), use.names = FALSE),
    c(var_f, var_f + mean_variance(fit)) / total,
    tolerance = 1e-4
  )
})

test_that("each random term counts, whatever its grouping and structure", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  withr::local_seed(1)
  n <- 240
  d <- data.frame(g = factor(rep(1:12, each = 20)), x = stats::rnorm(n))
  d$b <- factor(rep(1:4, 60))
  gb <- interaction(d$g, d$b)
  eta <- 0.4 * d$x + stats::rnorm(12)[d$g] + stats::rnorm(48)[gb]
  d$y <- eta + stats::rnorm(n)
  d$count <- stats::rpois(n, exp(1 + 0.6 * eta))
  # The mean over the rows of the variance of each term, by hand.
  slope <- mean(d$x^2)
  parts <- list(
    list("(1 | g / b)", function(v) v[[1L]][1, 1] + v[[2L]][1, 1]),
    list("(1 | g) + (0 + x | g)", function(v) {
      v[[1L]][1, 1] + slope * v[[2L]][1, 1]
    }),
    list("(x || g)", NULL),
    list("us(x | g)", function(v) {
      v[[1L]][1, 1] + 2 * mean(d$x) * v[[1L]][1, 2] + slope * v[[1L]][2, 2]
    })
  )
  r2 <- list()
  for (part in parts) {
    f <- stats::as.formula(paste("y ~ x +", part[[1L]]))
    tmb <- suppressWarnings(glmmTMB::glmmTMB(f, d))
    r2[[part[[1L]]]] <- unlist(.nakagawa_r2(tmb))
    if (!is.null(part[[2L]])) {
      var_f <- stats::var(d$x * glmmTMB::fixef(tmb)$cond[["x"]])
      var_g <- part[[2L]](glmmTMB::VarCorr(tmb)$cond)
      total <- var_f + var_g + stats::sigma(tmb)^2
      expect_equal(
        unname(r2[[part[[1L]]]]),
        c(var_f, var_f + var_g) / total,
        tolerance = 1e-6,
        info = part[[1L]]
      )
    }
    # lme4 reads the same terms.
    mer <- suppressMessages(suppressWarnings(
      lme4::lmer(
        stats::as.formula(paste("y ~ x +", sub("us", "", part[[1L]]))),
        d,
        REML = FALSE
      )
    ))
    expect_equal(
      unlist(.nakagawa_r2(mer)),
      r2[[part[[1L]]]],
      tolerance = 1e-3,
      info = part[[1L]]
    )
  }
  # Two writings of one model.
  expect_equal(
    r2[["(x || g)"]],
    r2[["(1 | g) + (0 + x | g)"]],
    tolerance = 1e-6
  )
  # The null of a family with a log link keeps these terms.
  for (part in c("(1 | g / b)", "(x || g)", "diag(x | g)")) {
    f <- stats::as.formula(paste("count ~ x +", part))
    tmb <- suppressWarnings(glmmTMB::glmmTMB(f, d, family = stats::poisson()))
    expect_equal(
      attr(stats::logLik(.nakagawa_null_fit(tmb)), "df"),
      attr(stats::logLik(tmb), "df") - 1,
      info = part
    )
    expect_true(is.finite(.nakagawa_r2(tmb)$conditional), info = part)
  }
})

test_that("a covariance over time gives the R^2 of the repeated rows", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  withr::local_seed(2)
  # Four rows at each time: alone and repeated, a row would leave no
  # residual variance beside the effect of its time.
  d <- expand.grid(row = 1:4, time = 1:5, g = 1:40)
  d$x <- stats::rnorm(nrow(d))
  u <- as.numeric(replicate(
    40,
    stats::arima.sim(list(ar = 0.6), 5, sd = 0.6)
  ))
  d$y <- 0.5 * d$x + rep(u, each = 4) + stats::rnorm(nrow(d), sd = 0.5)
  d$w <- rep(1:2, length.out = nrow(d))
  d$time <- factor(d$time)
  d$g <- factor(d$g)
  f <- y ~ x + ar1(time + 0 | g)
  fit <- glmmTMB::glmmTMB(f, d, weights = w)
  twin <- glmmTMB::glmmTMB(f, d[rep(seq_len(nrow(d)), d$w), ])
  expect_equal(
    unlist(.nakagawa_r2(fit)),
    unlist(.nakagawa_r2(twin)),
    tolerance = 1e-3
  )
  # One variance for every time: that of the first.
  var_f <- .nakagawa_wvar(d$x * glmmTMB::fixef(fit)$cond[["x"]], d$w)
  var_g <- glmmTMB::VarCorr(fit)$cond$g[1, 1]
  expect_equal(
    .nakagawa_r2(fit)$conditional,
    (var_f + var_g) / (var_f + var_g + stats::sigma(fit)^2),
    tolerance = 1e-6
  )
})

test_that("weights whose sum is under the number of rows give a finite R^2", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  w <- rep(c(0.5, 1, 1.5, 2), length.out = nrow(d))
  r2 <- lapply(c(1, 1 / 50, 1 / 800), function(k) {
    d$w <- w * k
    unlist(.nakagawa_r2(.nkf_fit("num", stats::gaussian(), d, weights = w)))
  })
  # The estimates do not depend on the scale of the weights. The last sum
  # is under 1: sum(w) - 1 would be negative.
  expect_equal(r2[[2L]], r2[[1L]], tolerance = 0.01)
  expect_equal(r2[[3L]], r2[[1L]], tolerance = 0.01)
})

test_that("na.exclude gives the R^2 and the ICC of na.omit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  d$x[c(3, 40, 77)] <- NA
  d$w <- rep(1:2, length.out = nrow(d))
  read <- function(action) {
    withr::local_options(na.action = action)
    fits <- list(
      lme4::lmer(num ~ x + (1 | g), d),
      lme4::lmer(num ~ x + (1 | g), d, weights = w),
      lme4::glmer(pois ~ x + (1 | g), d, family = stats::poisson()),
      glmmTMB::glmmTMB(pois ~ x + (1 | g), d, family = stats::poisson())
    )
    lapply(fits, function(fit) {
      icc <- if (inherits(fit, "merMod")) {
        as_regression_frame(fit)$info$random_effects$icc
      }
      c(unlist(.nakagawa_r2(fit)), icc = icc)
    })
  }
  omit <- read("na.omit")
  expect_true(all(is.finite(unlist(omit))))
  expect_equal(read("na.exclude"), omit, tolerance = 1e-8)
})

test_that("a glmmTMB fit given starting values keeps its R^2 and its ICC", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .nkf_data()
  plain <- glmmTMB::glmmTMB(pois ~ x + (1 | g), d, family = stats::poisson())
  # `beta` has the length of the coefficients of the model, not of its null.
  started <- glmmTMB::glmmTMB(
    pois ~ x + (1 | g),
    d,
    family = stats::poisson(),
    start = list(beta = unname(glmmTMB::fixef(plain)$cond))
  )
  fr <- expect_no_warning(as_regression_frame(started))
  r2 <- unlist(fr$info$fit_stats[c("r2_marginal", "r2_conditional")])
  expect_true(all(is.finite(r2)))
  expect_lt(r2[["r2_conditional"]], 0.99)
  expect_equal(
    r2,
    unlist(.nakagawa_r2(plain)),
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
  expect_equal(
    fr$info$random_effects$icc,
    as_regression_frame(plain)$info$random_effects$icc,
    tolerance = 1e-5
  )
})

test_that("a Poisson glmer with an expression as its outcome has its R^2", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .nkf_data()
  d$more <- d$pois + 1
  # The null model is written from the formula, whose outcome is a call.
  written <- lme4::glmer(
    I(pois + 1) ~ x + (1 | g),
    d,
    family = stats::poisson()
  )
  column <- lme4::glmer(more ~ x + (1 | g), d, family = stats::poisson())
  stats_of <- function(fit) {
    fr <- as_regression_frame(fit)
    unlist(fr$info$fit_stats[c("r2_marginal", "r2_conditional")])
  }
  r2 <- expect_no_warning(stats_of(written))
  expect_true(all(is.finite(r2)))
  expect_equal(r2, stats_of(column), tolerance = 1e-8)
})
