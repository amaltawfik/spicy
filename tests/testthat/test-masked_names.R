# A column of the user's data must never stand in for a value spicy
# passes to a fitting function by name: lm(), glm() and the other
# model-frame functions look `weights`, `subset` and `offset` up in
# `data` first. Each site below was found by the sweep of 2026-12-17
# (dev/decisions/2026-12-17-divers.md) and is held by its oracle: the
# same model with the variable under another name.

mn_sleep <- function() {
  ss <- lme4::sleepstudy
  set.seed(42)
  u <- stats::setNames(runif(18, 1, 3), levels(ss$Subject))
  ss$w <- u[as.character(ss$Subject)]
  ss$z <- ss$w
  ss$pw <- rep(c(1, 2), length.out = nrow(ss))
  ss$hi <- as.integer(ss$Reaction > 300)
  ss
}

test_that("LR test of the random effects: a predictor named `w` is not the weights", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- mn_sleep()
  chi2 <- function(f) .null_lrt_merMod(f)$chi2
  # REML lmer, unweighted then with weights carried by another column.
  expect_equal(
    chi2(lme4::lmer(Reaction ~ Days + w + (1 | Subject), data = ss)),
    chi2(lme4::lmer(Reaction ~ Days + z + (1 | Subject), data = ss))
  )
  expect_equal(
    chi2(lme4::lmer(
      Reaction ~ Days + w + (1 | Subject),
      data = ss,
      weights = pw
    )),
    chi2(lme4::lmer(
      Reaction ~ Days + z + (1 | Subject),
      data = ss,
      weights = pw
    ))
  )
  # ML lmer and glmer: the null is lm() / glm(), whose likelihood is the
  # oracle.
  ml <- lme4::lmer(Reaction ~ Days + w + (1 | Subject), data = ss, REML = FALSE)
  expect_equal(
    chi2(ml),
    2 *
      (as.numeric(stats::logLik(ml)) -
        as.numeric(stats::logLik(lm(Reaction ~ Days + z, data = ss))))
  )
  gw <- lme4::glmer(hi ~ Days + w + (1 | Subject), data = ss, family = binomial)
  null <- glm(hi ~ Days + z, data = ss, family = binomial)
  expect_equal(
    chi2(gw),
    2 * (as.numeric(stats::logLik(gw)) - as.numeric(stats::logLik(null)))
  )
  gpw <- lme4::glmer(
    hi ~ Days + w + (1 | Subject),
    data = ss,
    family = binomial,
    weights = pw
  )
  gpz <- lme4::glmer(
    hi ~ Days + z + (1 | Subject),
    data = ss,
    family = binomial,
    weights = pw
  )
  expect_equal(chi2(gpw), chi2(gpz))
})

test_that("LR test of the random effects: the added columns take free names", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  ss <- mn_sleep()
  chi2 <- function(f) .null_lrt_merMod(f)$chi2
  # A predictor named as the response column of the refit.
  ss$.spicy_response. <- ss$w
  expect_equal(
    chi2(lme4::lmer(
      Reaction ~ Days + .spicy_response. + (1 | Subject),
      data = ss
    )),
    chi2(lme4::lmer(Reaction ~ Days + z + (1 | Subject), data = ss))
  )
  # A predictor named as the variance column of the REML null, which a
  # zero weight sends to nlme::gls().
  ss$pw0 <- ss$pw
  ss$pw0[1L] <- 0
  ss$.spicy_vw. <- ss$w
  expect_equal(
    chi2(lme4::lmer(
      Reaction ~ Days + .spicy_vw. + (1 | Subject),
      data = ss,
      weights = pw0
    )),
    chi2(lme4::lmer(
      Reaction ~ Days + z + (1 | Subject),
      data = ss,
      weights = pw0
    ))
  )
  expect_identical(.unused_column_name("a", c("b", "c")), "a")
  expect_identical(.unused_column_name("a", c("a", "a1")), "a2")
})

test_that("table_continuous_lm(): a covariate named `weights` is not the weights", {
  skip_on_cran()
  d <- mtcars
  d$am <- factor(d$am)
  set.seed(1)
  d$ww <- runif(32, 0.5, 2)
  d$weights <- d$hp
  d$cov2 <- d$hp
  a <- table_continuous_lm(
    d,
    select = mpg,
    by = am,
    covariates = weights,
    weights = ww,
    output = "data.frame"
  )
  b <- table_continuous_lm(
    d,
    select = mpg,
    by = am,
    covariates = cov2,
    weights = ww,
    output = "data.frame"
  )
  expect_equal(as.data.frame(a)[, -(1:2)], as.data.frame(b)[, -(1:2)])
  # The oracle: lm() with the weights passed by value.
  ref <- lm(mpg ~ am + hp, data = d, weights = d$ww)
  expect_equal(
    unname(as.data.frame(a)[1, 5]),
    unname(stats::coef(ref)[["am1"]])
  )
  # The name the weights take in the fit is refused as a covariate.
  d$.spicy_w. <- d$hp
  expect_error(
    table_continuous_lm(d, select = mpg, by = am, covariates = .spicy_w.),
    class = "spicy_invalid_input"
  )
})

test_that("cross_tab(): a variable named as the weights column keeps its values", {
  skip_on_cran()
  d <- mtcars
  d$`..spicy_w` <- d$gear
  d$g2 <- d$gear
  set.seed(2)
  d$wt2 <- runif(32, 1, 3)
  expect_equal(
    unname(as.matrix(as.data.frame(
      cross_tab(d, cyl, `..spicy_w`, weights = wt2, output = "data.frame")
    )[, -1L])),
    unname(as.matrix(as.data.frame(
      cross_tab(d, cyl, g2, weights = wt2, output = "data.frame")
    )[, -1L]))
  )
})

test_that("RMST and risk difference refuse the column names they reserve", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung
  d$.spicy_estimand_w. <- 1
  fit <- survival::coxph(survival::Surv(time, status) ~ age, data = d)
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 300),
    "reserve the column name",
    class = "spicy_invalid_input"
  )
})

test_that("the standardized refit of a mixed model keeps its rows and weights", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- mn_sleep()
  beta_of <- function(fit) {
    r <- table_regression(
      fit,
      standardized = "refit",
      show_columns = c("b", "beta"),
      output = "data.frame"
    )
    r[r$variable == "Days", ncol(r)]
  }
  # The oracle: lmer() on the z-scored model frame, its weights a column.
  # Under weights the z-scores are weighted (weights brought to the number
  # of rows, denominator n - 1).
  z_fit <- function(fit) {
    dz <- stats::model.frame(fit)
    w <- stats::model.weights(dz) %||% rep(1, nrow(dz))
    wn <- w * length(w) / sum(w)
    zw <- function(x) {
      m <- sum(wn * x) / sum(wn)
      (x - m) / sqrt(sum(wn * (x - m)^2) / (length(x) - 1))
    }
    dz$Reaction <- zw(dz$Reaction)
    dz$Days <- zw(dz$Days)
    dz$pw_z <- w
    lme4::fixef(lme4::lmer(
      Reaction ~ Days + (1 | Subject),
      data = dz,
      weights = pw_z
    ))[["Days"]]
  }
  fs <- lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = ss,
    subset = Days > 2
  )
  expect_equal(beta_of(fs), z_fit(fs))
  fw <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = ss, weights = pw)
  expect_equal(beta_of(fw), z_fit(fw))
})

test_that("Nakagawa R2 of a Poisson mixed model: a predictor named as the null response", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  # The Poisson formula refits the null model on the model frame, its
  # response under a column name of its own.
  gt <- lme4::grouseticks
  gt$.spicy_response. <- as.numeric(scale(gt$HEIGHT))
  f <- lme4::glmer(
    TICKS ~ YEAR + .spicy_response. + (1 | BROOD),
    data = gt,
    family = poisson
  )
  g <- broom::glance(table_regression(
    f,
    show_fit_stats = c("r2_marginal", "r2_conditional")
  ))
  ref <- suppressWarnings(performance::r2_nakagawa(f))
  expect_equal(g$r.squared.marginal, unname(ref$R2_marginal), tolerance = 1e-6)
  expect_equal(
    g$r.squared.conditional,
    unname(ref$R2_conditional),
    tolerance = 1e-6
  )
})

test_that("table_continuous_lm(): one level observed, a covariate named `weights`", {
  skip_on_cran()
  d <- mtcars
  d$g <- factor(ifelse(d$vs == 1, "a", "b"))
  d$y <- ifelse(d$g == "a", d$mpg, NA)
  d$weights <- d$hp
  d$ww <- d$wt
  r <- table_continuous_lm(
    d,
    select = y,
    by = g,
    covariates = weights,
    weights = ww,
    output = "data.frame"
  )
  # The oracle: the weighted fit of the one level, at the weighted mean
  # of the covariate.
  da <- d[d$g == "a", ]
  fa <- lm(y ~ hp, data = da, weights = da$ww)
  ref <- predict(fa, data.frame(hp = stats::weighted.mean(da$hp, da$ww)))
  expect_equal(r[["M (a)"]], unname(ref))
})
