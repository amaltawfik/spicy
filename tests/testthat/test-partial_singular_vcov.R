# The Wald test of a term under a cluster-robust matrix of too few clusters
# (.wald_singular(), R/regression_partial.R).

few_data <- function(n = 200L) {
  withr::local_seed(1L)
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(sample(c("a", "b"), n, TRUE)),
    h = factor(sample(c("u", "v", "w"), n, TRUE)),
    year = 2020 + stats::runif(n, 0, 5),
    id30 = rep(1:30, length.out = n)
  )
  d$y <- d$x + stats::rnorm(n) + stats::rnorm(30L)[d$id30]
  d$z <- stats::rbinom(n, 1L, stats::plogis(d$x))
  d
}

# The terms with a test, and the warnings of those without.
term_tests <- function(fit, cluster, token, type = "II") {
  w <- capture_warnings(
    tab <- table_regression(
      fit,
      vcov = "CR1",
      cluster = cluster,
      show_columns = c("b", token),
      partial_type = type,
      output = "long"
    )
  )
  tab <- as.data.frame(tab)
  tab <- tab[tab$estimate_type == token & !is.na(tab$statistic), ]
  list(
    tab = tab,
    w = grep("is not computed: the variance matrix", w, value = TRUE)
  )
}

test_that("a term of a singular cluster-robust matrix has no test", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- few_data()
  fits <- list(
    partial_f = lm(y ~ x + g * h, d),
    partial_chi2 = glm(z ~ x + g * h, binomial, d)
  )
  if (requireNamespace("lme4", quietly = TRUE)) {
    fits <- c(
      fits,
      partial_chi2 = lme4::lmer(y ~ x + g * h + (1 | id30), d)
    )
  }
  for (i in seq_along(fits)) {
    for (n_cl in 2:3) {
      got <- term_tests(
        fits[[i]],
        rep(seq_len(n_cl), length.out = nrow(d)),
        names(fits)[i]
      )
      info <- paste(class(fits[[i]])[1L], n_cl)
      # `g` and `h` are tested with `g:h`: 3 and 4 coefficients.
      for (term in c("g", "h", if (n_cl == 2L) "g:h")) {
        expect_true(
          any(grepl(sprintf(" of `%s`", term), got$w, fixed = TRUE)),
          info = paste(info, term)
        )
      }
      expect_setequal(
        got$tab$term,
        c("x", if (n_cl == 3L) c("gb:hv", "gb:hw"))
      )
      expect_true(all(got$tab$statistic >= 0), info = info)
    }
  }
})

test_that("the Type III test has the same guard", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("lme4")
  d <- few_data()
  two <- rep(1:2, length.out = nrow(d))
  got <- term_tests(lm(y ~ x + g * h, d), two, "partial_f", "III")
  expect_setequal(got$tab$term, c("x", "gb"))
  expect_length(got$w, 2L)
  fit <- lme4::lmer(y ~ x + g * h + (1 | id30), d)
  got <- term_tests(fit, two, "partial_chi2", "III")
  expect_setequal(got$tab$term, c("x", "gb"))
  expect_length(got$w, 2L)
})

test_that("a design far from its origin keeps its tests", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  # `g` and `g:year` are correlated at 1 to seven digits: the design is
  # ill-conditioned, the variance matrix is not singular.
  d <- few_data()
  far <- lm(y ~ g * year, d)
  near <- lm(y ~ g * I(year - 2022), d)
  V <- sandwich::vcovCL(far, d$id30, type = "HC1")
  V0 <- sandwich::vcovCL(near, d$id30, type = "HC1")
  for (k in 1:2) {
    label <- function(fit) attr(terms(fit), "term.labels")[k]
    a <- .term_wald_test(far, label(far), V)
    b <- .term_wald_test(near, label(near), V0)
    expect_equal(a$chi2, b$chi2, tolerance = 1e-3)
    expect_equal(a$df, 1L)
  }
  two <- rep(1:2, length.out = nrow(d))
  V <- sandwich::vcovCL(far, two, type = "HC1")
  expect_null(.term_wald_test(far, "g", V))
  expect_null(.term_wald_test(far, "year", V))
})

test_that("the variance of the model itself is not read as singular", {
  V <- matrix(c(1, 0.5, 0.5, 1), 2L)
  expect_false(.wald_singular(V, NULL, 1:2))
  expect_false(.wald_singular(V, V, 1:2))
  expect_false(.wald_singular(V, matrix(1, 2L, 2L), 1:2))
  expect_false(.wald_singular(V, matrix(NaN, 2L, 2L), 1:2))
  expect_true(.wald_singular(matrix(1, 2L, 2L), V, 1:2))
  # Neither unit of the variables nor sign of the rounding matters.
  u <- diag(c(1e-6, 1e6))
  expect_false(.wald_singular(u %*% V %*% u, u %*% diag(2) %*% u, 1:2))
  expect_true(.wald_singular(matrix(c(1, 1, 1, 1 - 1e-13), 2L), V, 1:2))
  expect_identical(.wald_stat(c(-1e13)), NA_real_)
  expect_identical(.wald_stat(Inf), NA_real_)
})
