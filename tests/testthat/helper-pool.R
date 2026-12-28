# Models fitted on imputed data sets, for the tests of R/regression_pool.R.

# `m` completed copies of one simulated data set: `x` (numeric) and `g`
# (factor) have holes filled at random, the other columns are complete.
pool_sets <- function(m = 5L, n = 240L) {
  withr::local_seed(20261223)
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    w = stats::runif(n),
    id = factor(rep(seq_len(24L), length.out = n))
  )
  lin <- d$x + 0.8 * (d$g == "b") + 0.6 * stats::rnorm(24L)[d$id]
  d$y <- lin + stats::rnorm(n)
  d$z <- stats::rbinom(n, 1L, stats::plogis(lin / 2))
  d$count <- stats::rnbinom(n, size = 1.5, mu = exp(0.5 + 0.3 * lin))
  d$o <- cut(
    lin + stats::rlogis(n),
    c(-Inf, -1, 1, Inf),
    labels = c("low", "mid", "high")
  )
  d$time <- stats::rexp(n, exp(0.4 * lin))
  d$event <- stats::rbinom(n, 1L, 0.7)
  hole_x <- sample(n, 50L)
  hole_g <- sample(n, 40L)
  lapply(seq_len(m), function(k) {
    d$x[hole_x] <- d$y[hole_x] / 2 + stats::rnorm(50L)
    d$g[hole_g] <- sample(c("a", "b", "c"), 40L, TRUE)
    d
  })
}

# The "mira" object of `expr` fitted in each data set, the variables read
# as `with()` reads them (the call of the fits has no `data`).
pool_fits <- function(expr, sets = pool_sets()) {
  mice::as.mira(lapply(sets, function(d) eval(expr, d, globalenv())))
}

# One call per class table_regression() pools.
pool_calls <- function() {
  list(
    lm = quote(lm(y ~ x + g)),
    glm = quote(glm(z ~ x + g, family = binomial)),
    negbin = quote(MASS::glm.nb(count ~ x + g)),
    polr = quote(MASS::polr(o ~ x + g, Hess = TRUE)),
    clm = quote(ordinal::clm(o ~ x + g)),
    multinom = quote(nnet::multinom(o ~ x + g, trace = FALSE, reltol = 1e-12)),
    mblogit = quote(mclogit::mblogit(o ~ x + g, trace = FALSE)),
    coxph = quote(survival::coxph(survival::Surv(time, event) ~ x + g))
  )
}

# The coefficient rows of a pooled table, cut-points included, without the
# reference levels.
pool_rows <- function(tab) {
  td <- as.data.frame(broom::tidy(tab))
  td[!is.na(td$estimate) & td$estimate_type == "B", ]
}
