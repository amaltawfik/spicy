# A predictor the data hold as a matrix of one column, that of scale(). The
# reference is the twin model, fitted on the vector the matrix holds: same
# coefficients, so the same rows, standard errors included.

mp_rows <- function(fit, show = c("b", "se", "ame", "ame_se"), ...) {
  tab <- as.data.frame(table_regression(
    fit,
    show_columns = show,
    output = "long",
    ...
  ))
  keep <- c("term", "outcome_level", "estimate_type", "estimate", "std.error")
  tab[!tab$is_reference %in% TRUE, intersect(keep, names(tab))]
}

# The rows of `fit` are those of `twin`, those of `type` included and none
# empty. The table of `fit` gives no warning.
mp_expect_twin <- function(fit, twin, type = "ame", ...) {
  force(fit)
  want <- mp_rows(twin, ...)
  expect_gt(sum(want$estimate_type == type), 0L)
  expect_true(all(is.finite(want$estimate)))
  got <- expect_no_warning_except_deprecated(mp_rows(fit, ...))
  expect_equal(got, want, tolerance = 1e-6)
}

# `d` with its column `x` as scale() gives it, and as a vector.
mp_scaled <- function(d, ...) {
  matrix <- vector <- d
  matrix$x <- scale(d$x, ...)
  vector$x <- as.numeric(matrix$x)
  list(matrix = matrix, vector = vector)
}

for (id in c(
  "lm",
  "glm_logit",
  "polr",
  "clm",
  "multinom",
  "svyolr",
  "vglm_ordinal",
  "lmrob",
  "glmrob",
  "lm_robust",
  "feols_nofe",
  "glmmTMB",
  "selection"
)) {
  local({
    id <- id
    test_that(paste("a scale() column is read as its vector:", id), {
      skip_on_cran()
      skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
      # Skips a class whose package is missing.
      .class_fixture(id)
      d <- mp_scaled(.class_fixture_data())
      fit <- .CLASS_FIXTURES[[id]]$fit
      mp_expect_twin(fit(d$matrix), fit(d$vector))
    })
  })
}

test_that("a scale() column is read as its vector: gam and bam", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("mgcv")
  # The data of a gam are found where its table is called.
  d <- mp_scaled(.class_fixture_data())
  dm <- d$matrix
  dv <- d$vector
  mp_expect_twin(
    mgcv::gam(y ~ x + s(z) + g, data = dm),
    mgcv::gam(y ~ x + s(z) + g, data = dv)
  )
  mp_expect_twin(
    mgcv::bam(cnt ~ x + s(z), family = poisson, data = dm),
    mgcv::bam(cnt ~ x + s(z), family = poisson, data = dv)
  )
  # The offset becomes a term of the formula, after the predictors.
  mp_expect_twin(
    mgcv::gam(cnt ~ x + g, family = poisson, data = dm, offset = log(w)),
    mgcv::gam(cnt ~ x + g, family = poisson, data = dv, offset = log(w))
  )
})

test_that("the slope of a transformed scale() column has the step of its vector", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  # log() bends within the default step at the small values of `x`.
  d <- .class_fixture_data()
  d$x <- exp(2.5 * d$x)
  d <- mp_scaled(d, center = FALSE)
  mp_expect_twin(lm(y ~ log(x) + g, d$matrix), lm(y ~ log(x) + g, d$vector))
  mp_expect_twin(
    MASS::polr(ord ~ log(x) + g, d$matrix, Hess = TRUE),
    MASS::polr(ord ~ log(x) + g, d$vector, Hess = TRUE)
  )
})

test_that("a term read off all the rows of a scale() column is held", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  # The first row and one row in two have the minimum of the whole column.
  d <- .class_fixture_data()
  d <- mp_scaled(d[order(d$x), ])
  f <- yb ~ I((x - min(x))^2) + z
  mp_expect_twin(glm(f, binomial, d$matrix), glm(f, binomial, d$vector))
})

test_that("the standardized coefficient of a scale() column is that of its vector", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # Centered alone: its standard deviation is not 1.
  d <- .class_fixture_data()
  d$x <- 8 * d$x
  d <- mp_scaled(d, scale = FALSE)
  beta <- function(fit, twin) {
    mp_expect_twin(
      fit,
      twin,
      type = "beta",
      show = c("b", "beta"),
      standardized = "refit"
    )
  }
  beta(lm(y ~ x + g, d$matrix), lm(y ~ x + g, d$vector))
  beta(glm(yb ~ x + g, binomial, d$matrix), glm(yb ~ x + g, binomial, d$vector))
  beta(
    lme4::lmer(y ~ x + (1 | g), d$matrix),
    lme4::lmer(y ~ x + (1 | g), d$vector)
  )
})

test_that("the survival estimands of a scale() column are those of its vector", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- mp_scaled(.class_fixture_data())
  f <- survival::Surv(time, status) ~ x + g
  rmst <- function(fit) {
    withr::with_seed(
      1,
      mp_rows(fit, show = c("b", "rmst", "rmst_se"), tau = 1, boot_n = 20)
    )
  }
  want <- rmst(survival::coxph(f, d$vector))
  expect_gt(sum(want$estimate_type == "rmst"), 0L)
  expect_equal(rmst(survival::coxph(f, d$matrix)), want, tolerance = 1e-6)
})
