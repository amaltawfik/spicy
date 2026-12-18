# ---------------------------------------------------------------------------
# standardized = "refit" with an offset.
#
# An `offset =` argument lives in the "(offset)" column of the model
# frame. The refit takes it by value: kept as is when the response keeps
# its scale (glm, glmer, glmmTMB non-Gaussian), divided by sd(y) when the
# response is z-scored (lm, lmer, glmmTMB Gaussian), since
# (y - mean(y)) / sd(y) = (Xb - mean(y)) / sd(y) + o / sd(y) + e / sd(y).
# An offset written in the formula is not re-evaluated on the z-scored
# frame: lm / glm fall back to posthoc with a warning, the mixed engines
# omit the beta rows with a warning. Oracles are refits by hand.
# ---------------------------------------------------------------------------

.offset_data <- function() {
  set.seed(11)
  n <- 300
  d <- data.frame(
    x = rnorm(n, 5, 2),
    g = rnorm(n),
    expo = runif(n, 1, 20),
    f = factor(sample(c("a", "b", "c"), n, TRUE)),
    grp = factor(rep(1:30, each = 10))
  )
  d$lexpo <- log(d$expo)
  u <- rnorm(30, 0, 0.3)[d$grp]
  d$y <- rpois(
    n,
    exp(-1 + 0.2 * d$x + 0.3 * d$g + 0.2 * (d$f == "b") + d$lexpo + u)
  )
  d$yy <- 2 +
    0.5 * d$x +
    0.8 * d$g +
    0.4 * (d$f == "c") +
    d$lexpo +
    u +
    rnorm(n)
  d
}

# The frame with the numeric predictors z-scored (response untouched).
.offset_dz <- function(d) {
  d$x <- as.numeric(scale(d$x))
  d$g <- as.numeric(scale(d$g))
  d
}

.offset_beta <- function(fit, standardized = "refit") {
  fr <- as_regression_frame(
    fit,
    model_id = "M1",
    show_columns = c("b", "beta"),
    standardized = standardized
  )
  be <- fr$coefs[fr$coefs$estimate_type == "beta", , drop = FALSE]
  stats::setNames(be$estimate, be$term)
}

.offset_terms <- c("x", "g", "fb", "fc")


test_that("lm refit keeps an offset argument, divided by sd(y)", {
  skip_on_cran()
  d <- .offset_data()
  fit <- lm(yy ~ x + g + f, data = d, offset = lexpo)
  dz <- .offset_dz(d)
  dz$yy <- as.numeric(scale(d$yy))
  dz$o <- d$lexpo / sd(d$yy)
  oracle <- coef(lm(yy ~ x + g + f, data = dz, offset = o))
  got <- .offset_beta(fit)
  expect_equal(
    got[names(oracle)],
    oracle,
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  # Without the offset the slopes differ: the test would catch its loss.
  no_off <- coef(lm(yy ~ x + g + f, data = dz))
  expect_gt(max(abs(got[.offset_terms] - no_off[.offset_terms])), 0.01)
  # Linear model: refit and posthoc agree on the slopes.
  expect_equal(
    got[.offset_terms],
    .offset_beta(fit, "posthoc")[.offset_terms],
    tolerance = 1e-8
  )
})

test_that("glm refit keeps an offset argument as is (Poisson, Gaussian)", {
  skip_on_cran()
  d <- .offset_data()
  dz <- .offset_dz(d)
  fit <- glm(y ~ x + g + f, data = d, family = poisson, offset = lexpo)
  oracle <- coef(glm(
    y ~ x + g + f,
    data = dz,
    family = poisson,
    offset = lexpo
  ))
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  no_off <- coef(glm(y ~ x + g + f, data = dz, family = poisson))
  expect_gt(
    max(abs(.offset_beta(fit)[.offset_terms] - no_off[.offset_terms])),
    0.01
  )

  # A Gaussian glm is x-standardized: the response and the offset keep
  # their scale.
  fit <- suppressWarnings(
    glm(yy ~ x + g + f, data = d, family = gaussian, offset = lexpo)
  )
  oracle <- coef(glm(yy ~ x + g + f, data = dz, offset = lexpo))
  expect_equal(
    suppressWarnings(.offset_beta(fit))[names(oracle)],
    oracle,
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
})

test_that("glm refit keeps the offset with weights, subset and missing rows", {
  skip_on_cran()
  d <- .offset_data()
  d$w <- runif(nrow(d), 0.5, 2)
  d$x[c(3, 17)] <- NA
  fit <- glm(
    y ~ x + g,
    data = d,
    family = poisson,
    offset = lexpo,
    weights = w,
    subset = g > -1.5
  )
  mf <- model.frame(fit)
  dz <- data.frame(
    y = mf$y,
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g))
  )
  oracle <- coef(glm(
    y ~ x + g,
    data = dz,
    family = poisson,
    offset = mf[["(offset)"]],
    weights = mf[["(weights)"]]
  ))
  expect_equal(
    .offset_beta(fit)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-8
  )

  fit <- lm(
    yy ~ x + g,
    data = d,
    offset = lexpo,
    weights = w,
    subset = g > -1.5
  )
  mf <- model.frame(fit)
  dz <- data.frame(
    yy = as.numeric(scale(mf$yy)),
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g))
  )
  oracle <- coef(lm(
    yy ~ x + g,
    data = dz,
    offset = mf[["(offset)"]] / sd(mf$yy),
    weights = mf[["(weights)"]]
  ))
  expect_equal(
    .offset_beta(fit)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-8
  )
})

test_that("brglmFit refit keeps an offset argument", {
  skip_on_cran()
  skip_if_not_installed("brglm2")
  d <- .offset_data()
  fit <- glm(
    y ~ x + g + f,
    data = d,
    family = poisson,
    offset = lexpo,
    method = brglm2::brglmFit
  )
  oracle <- coef(glm(
    y ~ x + g + f,
    data = .offset_dz(d),
    family = poisson,
    offset = lexpo,
    method = brglm2::brglmFit
  ))
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})

test_that("an offset in the formula still falls back to posthoc for lm / glm", {
  skip_on_cran()
  d <- .offset_data()
  fit <- glm(y ~ x + g + f + offset(lexpo), data = d, family = poisson)
  expect_warning(got <- .offset_beta(fit), class = "spicy_fallback")
  b <- coef(fit)
  oracle <- b[c("x", "g")] * c(sd(d$x), sd(d$g))
  expect_equal(got[c("x", "g")], oracle, tolerance = 1e-8)
  # The posthoc values equal the refit with the offset kept.
  refit <- coef(glm(
    y ~ x + g + f,
    data = .offset_dz(d),
    family = poisson,
    offset = lexpo
  ))
  expect_equal(got[c("x", "g")], refit[c("x", "g")], tolerance = 1e-8)
})

test_that("lmer refit keeps an offset argument, divided by sd(y)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .offset_data()
  fit <- lme4::lmer(yy ~ x + g + f + (1 | grp), data = d, offset = lexpo)
  dz <- .offset_dz(d)
  dz$yy <- as.numeric(scale(d$yy))
  dz$o <- d$lexpo / sd(d$yy)
  oracle <- lme4::fixef(lme4::lmer(
    yy ~ x + g + f + (1 | grp),
    data = dz,
    offset = o
  ))
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})

test_that("lmer refit keeps the offset with weights and subset", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .offset_data()
  d$w <- runif(nrow(d), 0.5, 2)
  fit <- lme4::lmer(
    yy ~ x + g + (1 | grp),
    data = d,
    offset = lexpo,
    weights = w,
    subset = g > -1.5
  )
  mf <- model.frame(fit)
  dz <- data.frame(
    yy = as.numeric(scale(mf$yy)),
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g)),
    grp = mf$grp
  )
  oracle <- lme4::fixef(lme4::lmer(
    yy ~ x + g + (1 | grp),
    data = dz,
    offset = mf[["(offset)"]] / sd(mf$yy),
    weights = mf[["(weights)"]]
  ))
  expect_equal(
    .offset_beta(fit)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-6
  )
})

# A `subset` alone, on a numeric variable of the model: the refit takes
# the rows of the model frame, and the condition is not applied a second
# time to the standardized values (0.14.1 gave x = 0.3972 and g = 0.2573
# for the glmer below, against 0.3901 and 0.2751 here).
test_that("glmer refit under a subset alone takes the rows of the model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .offset_data()
  fit <- lme4::glmer(
    y ~ x + g + (1 | grp),
    data = d,
    family = poisson,
    subset = g > -1.5
  )
  mf <- model.frame(fit)
  expect_lt(nrow(mf), nrow(d))
  dz <- data.frame(
    y = mf$y,
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g)),
    grp = mf$grp
  )
  oracle <- lme4::fixef(lme4::glmer(
    y ~ x + g + (1 | grp),
    data = dz,
    family = poisson
  ))
  expect_equal(
    .offset_beta(fit)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-5
  )
})

test_that("glmmTMB refit under a subset alone takes the rows of the model", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .offset_data()
  # Poisson: the predictors are standardized; Gaussian: the response too.
  fit <- glmmTMB::glmmTMB(
    y ~ x + g + (1 | grp),
    data = d,
    family = poisson,
    subset = g > -1.5
  )
  mf <- model.frame(fit)
  expect_lt(nrow(mf), nrow(d))
  dz <- data.frame(
    y = mf$y,
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g)),
    grp = mf$grp
  )
  oracle <- glmmTMB::fixef(glmmTMB::glmmTMB(
    y ~ x + g + (1 | grp),
    data = dz,
    family = poisson
  ))$cond
  expect_equal(
    .offset_beta(fit)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-5
  )
  fit_g <- glmmTMB::glmmTMB(yy ~ x + g + (1 | grp), data = d, subset = g > -1.5)
  mf <- model.frame(fit_g)
  dz <- data.frame(
    yy = as.numeric(scale(mf$yy)),
    x = as.numeric(scale(mf$x)),
    g = as.numeric(scale(mf$g)),
    grp = mf$grp
  )
  oracle <- glmmTMB::fixef(glmmTMB::glmmTMB(
    yy ~ x + g + (1 | grp),
    data = dz
  ))$cond
  expect_equal(
    .offset_beta(fit_g)[c("x", "g")],
    oracle[c("x", "g")],
    tolerance = 1e-5
  )
})

test_that("glmer refit keeps an offset argument as is", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .offset_data()
  fit <- lme4::glmer(
    y ~ x + g + f + (1 | grp),
    data = d,
    family = poisson,
    offset = lexpo
  )
  oracle <- lme4::fixef(lme4::glmer(
    y ~ x + g + f + (1 | grp),
    data = .offset_dz(d),
    family = poisson,
    offset = lexpo
  ))
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})

test_that("glmmTMB refit keeps an offset argument (Poisson, Gaussian)", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .offset_data()
  dz <- .offset_dz(d)
  fit <- glmmTMB::glmmTMB(
    y ~ x + g + f + (1 | grp),
    data = d,
    family = poisson,
    offset = lexpo
  )
  oracle <- glmmTMB::fixef(glmmTMB::glmmTMB(
    y ~ x + g + f + (1 | grp),
    data = dz,
    family = poisson,
    offset = lexpo
  ))$cond
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-5,
    ignore_attr = TRUE
  )

  fit <- glmmTMB::glmmTMB(yy ~ x + g + f + (1 | grp), data = d, offset = lexpo)
  dz$yy <- as.numeric(scale(d$yy))
  dz$o <- d$lexpo / sd(d$yy)
  oracle <- glmmTMB::fixef(glmmTMB::glmmTMB(
    yy ~ x + g + f + (1 | grp),
    data = dz,
    offset = o
  ))$cond
  expect_equal(
    .offset_beta(fit)[names(oracle)],
    oracle,
    tolerance = 1e-5,
    ignore_attr = TRUE
  )
})

test_that("an offset in the formula of a mixed model still omits the betas", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .offset_data()
  fit <- lme4::glmer(
    y ~ x + g + offset(lexpo) + (1 | grp),
    data = d,
    family = poisson
  )
  # The warning names the way out: the `offset` argument.
  expect_warning(
    got <- .offset_beta(fit),
    "through the `offset` argument",
    class = "spicy_fallback"
  )
  expect_length(got, 0L)
  # Without an offset in the formula, the line is not shown.
  inline <- suppressWarnings(lme4::glmer(
    y ~ I(x^2) + g + (1 | grp),
    data = d,
    family = poisson
  ))
  w <- NULL
  withCallingHandlers(
    .offset_beta(inline),
    spicy_fallback = function(c) {
      w <<- conditionMessage(c)
      invokeRestart("muffleWarning")
    }
  )
  expect_match(w, "inline function calls", fixed = TRUE)
  expect_false(grepl("offset", w, fixed = TRUE))
})
