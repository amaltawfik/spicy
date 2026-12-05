# The AME of a glm under a cluster-robust variance. Its SE is the delta
# method under spicy's matrix: marginaleffects::avg_slopes() given
# clubSandwich::vcovCR(), whatever the formula. Its df are the
# Satterthwaite df of the delta-method contrast: the Jacobian of the AME,
# tested by clubSandwich::linear_contrast(), as the contrast of an lm.

# Few informative clusters: 40 clusters, 8 of which hold `militaire` = 1.
agc_data <- function(G = 40L, G_inf = 8L, seed = 20261130L) {
  set.seed(seed)
  sz <- sample(15:45, G, replace = TRUE)
  d <- data.frame(pays = factor(rep(sprintf("c%02d", seq_len(G)), sz)))
  n <- nrow(d)
  d$militaire <- 0L
  for (g in seq_len(G_inf)) {
    rows <- which(as.integer(d$pays) == g)
    len <- sample(4:10, 1)
    start <- sample(seq_len(length(rows) - len + 1L), 1)
    d$militaire[rows[start:(start + len - 1L)]] <- 1L
  }
  d$x1 <- rnorm(n) + rnorm(G, 0, 0.7)[d$pays]
  d$x2 <- rnorm(G)[d$pays]
  d$parti <- rbinom(n, 1, 0.3)
  u <- rnorm(G, 0, 0.6)[d$pays]
  eta <- -3.3 + 0.9 * d$militaire + 0.3 * d$x1 + 0.25 * d$x2 + 0.2 * d$parti + u
  d$y <- rbinom(n, 1, plogis(eta))
  d$o <- factor(
    cut(d$x1, 3, labels = c("lo", "mid", "hi")),
    ordered = TRUE
  )
  d$cnt <- rnbinom(n, size = 2, mu = exp(0.5 + 0.3 * d$x1 + u))
  d$pos <- rgamma(n, shape = 5, rate = 5 / exp(0.2 * d$x1 + u))
  d
}

# The AME rows of the table.
agc_ame <- function(fit, d, vcov = "CR2", ...) {
  td <- suppressWarnings(broom::tidy(table_regression(
    fit,
    vcov = vcov,
    cluster = d$pays,
    show_columns = c("b", "ame", "ame_ci", "ame_p"),
    ...
  )))
  as.data.frame(td[td$estimate_type == "ame", ])
}

# marginaleffects under the same matrix, with the key of each row in the
# table: the variable, or the variable and its level.
agc_me <- function(fit, d, type = "CR2") {
  V <- clubSandwich::vcovCR(fit, type = type, cluster = d$pays)
  # The data are passed: the fit's environment does not hold them, and
  # the model frame holds the basis of poly(), not x1.
  me <- marginaleffects::avg_slopes(fit, vcov = V, newdata = d)
  lvl <- sub(" - .*$", "", me$contrast)
  is_fac <- !me$contrast %in% c("dY/dX", "1 - 0")
  list(
    me = me,
    V = V,
    key = ifelse(is_fac, paste0(me$term, lvl), me$term)
  )
}

agc_formulas <- list(
  main = y ~ militaire + x1 + x2 + parti,
  interaction = y ~ militaire * x1 + parti,
  poly = y ~ poly(x1, 2) + parti,
  ordered = y ~ o + parti
)

# A binomial glm whose formula sees the data: the AME of poly(x1, 2)
# reads x1 again from the fit's environment.
agc_glm <- function(nm, d) {
  f <- agc_formulas[[nm]]
  environment(f) <- environment()
  glm(f, family = binomial, data = d)
}

test_that("the SE of a glm AME under CR1 and CR2 is the delta method under vcovCR", {
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- agc_data()
  for (nm in names(agc_formulas)) {
    fit <- agc_glm(nm, d)
    for (type in c("CR1", "CR2")) {
      o <- agc_me(fit, d, type)
      a <- agc_ame(fit, d, vcov = type)
      i <- match(o$key, a$term)
      expect_false(anyNA(i), label = paste(nm, type))
      expect_equal(a$estimate[i], o$me$estimate, label = paste(nm, type))
      expect_equal(
        a$std.error[i],
        o$me$std.error,
        tolerance = 1e-8,
        label = paste(nm, type)
      )
    }
  }
})
