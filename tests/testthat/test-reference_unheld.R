# ---------------------------------------------------------------------------
# A factor whose first level no row of the fit holds: rows of zero weight, or
# the domain of a calibrated design. The AME are those of the model fitted on
# the other rows, their levels dropped, whatever the coding of the factor.
# ---------------------------------------------------------------------------

unheld_data <- function(level = "a") {
  data(api, package = "survey", envir = environment())
  at <- stats::quantile(apiclus1$enroll, 0:4 / 4)
  d <- transform(
    apiclus1,
    award = as.integer(awards == "Yes"),
    grade = cut(
      api00,
      c(0, 600, 700, 1000),
      labels = c("low", "mid", "high"),
      ordered_result = TRUE
    ),
    g = cut(enroll, at, labels = c("a", "b", "c", "d"), include.lowest = TRUE)
  )
  d$w <- as.numeric(d$g != level)
  d
}

unheld_raked <- function(d) {
  survey::rake(
    survey::svydesign(ids = ~dnum, weights = ~pw, data = d, fpc = ~fpc),
    list(~stype, ~sch.wide),
    list(
      data.frame(stype = c("E", "H", "M"), Freq = c(4421, 755, 1018)),
      data.frame(sch.wide = c("No", "Yes"), Freq = c(1072, 5122))
    )
  )
}

# The rows held, with `d` as the reference.
unheld_kept <- function(d) {
  d <- droplevels(d[d$w > 0, ])
  d$g <- stats::relevel(d$g, "d")
  d
}

# The AME of the levels of `g`, by term, those without one left out.
unheld_ame <- function(fit, ...) {
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long", ...)
  )
  rows <- rows[rows$estimate_type == "ame" & startsWith(rows$term, "g"), ]
  rows <- rows[!is.na(rows$estimate), ]
  stats::setNames(rows$estimate, rows$term)
}

unheld_codings <- list(
  treatment = NULL,
  sum = list(g = "contr.sum"),
  poly = list(g = "contr.poly"),
  last = list(g = "contr.SAS")
)

test_that("contrasts have their AME against the first level a row holds", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  d <- unheld_data()
  own <- droplevels(d[d$w > 0, ])
  # By hand: the mean of the levels at the same covariates.
  b <- stats::coef(stats::lm(api00 ~ g + ell, own))
  hand <- c(gc = b[["gc"]], gd = b[["gd"]])
  expect_equal(hand, c(gc = -5.3431, gd = -62.8969), tolerance = 1e-5)
  linear <- list(
    `0 + g` = stats::lm(api00 ~ 0 + g + ell, d, weights = w),
    sum = stats::lm(
      api00 ~ g + ell,
      d,
      weights = w,
      contrasts = unheld_codings$sum
    )
  )
  for (how in names(linear)) {
    expect_equal(unheld_ame(linear[[how]]), hand, info = how)
  }
  # A logistic model.
  effects <- function(fit, w = rep(1, nrow(own))) {
    p <- vapply(
      levels(own$g),
      function(l) {
        at <- replace(own, "g", factor(l, levels(own$g)))
        stats::weighted.mean(stats::predict(fit, at, type = "response"), w)
      },
      1
    )
    c(gc = p[["c"]] - p[["b"]], gd = p[["d"]] - p[["b"]])
  }
  logistic <- stats::glm(award ~ g + ell, stats::binomial(), own)
  hand <- effects(logistic)
  expect_gt(min(abs(hand)), 1e-3)
  for (fit in list(
    stats::glm(award ~ 0 + g + ell, stats::binomial(), d, weights = w),
    stats::glm(
      award ~ g + ell,
      stats::binomial(),
      d,
      weights = w,
      contrasts = unheld_codings$sum
    )
  )) {
    expect_equal(unheld_ame(fit), hand, tolerance = 1e-6)
  }
  # A domain, whose rows outside have a weight of 0 on a raked design.
  raked <- unheld_raked(d)
  own$wt <- stats::weights(raked)[d$w > 0]
  logistic <- suppressWarnings(
    stats::glm(award ~ g + ell, stats::quasibinomial(), own, weights = wt)
  )
  hand <- effects(logistic, own$wt)
  part <- subset(raked, g != "a")
  # survey warns that the rows of zero weight are out of the dispersion.
  fits <- suppressWarnings(list(
    survey::svyglm(award ~ 0 + g + ell, part, family = stats::quasibinomial()),
    survey::svyglm(
      award ~ g + ell,
      part,
      family = stats::quasibinomial(),
      contrasts = list(g = "contr.sum")
    )
  ))
  for (fit in fits) {
    expect_equal(unheld_ame(fit), hand, tolerance = 1e-6)
  }
})

test_that("the AME of a feols are against the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  skip_if_not_installed("fixest")
  d <- unheld_data()
  feols <- function(...) suppressMessages(fixest::feols(...))
  hand <- stats::coef(feols(api00 ~ g + ell, unheld_kept(d)))[c("gb", "gc")]
  expect_gt(min(abs(hand)), 50)
  for (fit in list(
    feols(api00 ~ g + ell, d, weights = ~w),
    feols(api00 ~ g + ell, d[d$w > 0, ])
  )) {
    expect_equal(unheld_ame(fit), hand, tolerance = 1e-6)
  }
})

test_that("a reference some rows hold stays the one of the AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  # No row of `c`: the first level, or the last under `contr.SAS`, is held, and
  # contrasts have no AME for `c`.
  d <- unheld_data("c")
  own <- droplevels(d[d$w > 0, ])
  for (how in names(unheld_codings)) {
    coding <- unheld_codings[[how]]
    fit <- stats::lm(api00 ~ g + ell, d, weights = w, contrasts = coding)
    kept <- stats::lm(api00 ~ g + ell, own, contrasts = coding)
    ame <- unheld_ame(fit)
    expect_length(ame, 2L)
    expect_equal(ame, unheld_ame(kept), info = how)
  }
  # Every level held.
  d <- unheld_data("none")
  for (how in names(unheld_codings)) {
    coding <- unheld_codings[[how]]
    fit <- stats::lm(api00 ~ g + ell, d, weights = w, contrasts = coding)
    bare <- stats::lm(api00 ~ g + ell, d, contrasts = coding)
    expect_equal(unheld_ame(fit), unheld_ame(bare), info = how)
  }
})
