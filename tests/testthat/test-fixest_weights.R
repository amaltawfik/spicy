# Weighted fixest fits and fixest fits with an offset (audit of the
# weights, 2026-12-19): the McFadden R-squared, whose null model fixest
# computes without the offset and with weights that are not those of its
# log-likelihood, and the maximum-likelihood estimators that ignore
# `weights`.

# MASS::birthwt with fixed weights, integer (`w`) and not (`wf`).
.fxw_data <- function() {
  d <- MASS::birthwt
  d$race <- factor(d$race)
  d$w <- rep(c(1, 3, 2), length.out = nrow(d))
  d$wf <- d$w + 0.37
  d
}

# McFadden's R-squared of the weighted glm twin: 1 - ll / ll0, ll0 that of
# the weighted model with the constant alone.
.fxw_glm_pr2 <- function(formula, d, w) {
  d$ww <- w
  g <- stats::glm(formula, stats::poisson(), d, weights = ww)
  g0 <- stats::glm(
    stats::update(formula, . ~ 1),
    stats::poisson(),
    d,
    weights = ww
  )
  1 - as.numeric(stats::logLik(g)) / as.numeric(stats::logLik(g0))
}

test_that("a weighted Poisson fixest fit has the McFadden R-squared of the weighted glm", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  # fixest 0.14.2 weights the sums of the null log-likelihood but not its
  # log-factorial term: its own "pr2" is -0.11 and -0.13 here, where the
  # weighted glm gives 0.04. Two IRLS fits of one model: measured gap
  # with the glm 2e-16 at most (Windows, R 4.6.2).
  fit <- fixest::fepois(ftv ~ age + lwt, d, weights = ~w)
  pr2 <- as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
  expect_equal(pr2, .fxw_glm_pr2(ftv ~ age + lwt, d, d$w), tolerance = 1e-6)
  # A model that nests its null model: between 0 and 1.
  expect_gt(pr2, 0.01)
  # Fixed effects and weights that are not integers.
  fit <- fixest::fepois(ftv ~ age + lwt | race, d, weights = ~wf)
  pr2 <- as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
  expect_equal(
    pr2,
    .fxw_glm_pr2(ftv ~ age + lwt + race, d, d$wf),
    tolerance = 1e-6
  )
  # feglm() with the Poisson family takes the same path.
  fit <- fixest::feglm(ftv ~ age + lwt, d, family = "poisson", weights = ~w)
  pr2 <- as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
  expect_equal(pr2, .fxw_glm_pr2(ftv ~ age + lwt, d, d$w), tolerance = 1e-6)
  # The row of the table.
  out <- capture.output(print(table_regression(fit)))
  row <- grep("McFadden)", out, fixed = TRUE, value = TRUE)
  expect_length(row, 1L)
  # A space before the digits: no minus sign.
  expect_match(row, "\\s0\\.0[0-9]")
  expect_match(paste(out, collapse = "\n"), "Weights: w.", fixed = TRUE)
})

test_that("a fixest fit with weights or an offset has the McFadden R-squared of the same glm", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  d$lo <- log(1 + (seq_len(nrow(d)) %% 7))
  shown <- function(fit) {
    as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
  }
  ll <- function(fit) as.numeric(stats::logLik(fit))
  # The null model of glm(): the constant alone, on the weights and the
  # offset of the fit. A binomial fit takes the Bernoulli log-likelihood
  # on its weights, which logLik() rounds when they are not integers.
  twin <- function(formula, family, w = 1, off = 0) {
    d$ww <- w
    d$oo <- off
    g <- suppressWarnings(stats::glm(
      formula,
      family,
      d,
      weights = ww,
      offset = oo
    ))
    g0 <- suppressWarnings(stats::glm(
      stats::update(formula, . ~ 1),
      family,
      d,
      weights = ww,
      offset = oo
    ))
    if (identical(family$family, "binomial")) {
      y <- d[[all.vars(formula)[1L]]]
      bern <- function(p) sum(d$ww * (y * log(p) + (1 - y) * log1p(-p)))
      1 - bern(stats::fitted(g)) / bern(stats::fitted(g0))
    } else {
      1 - ll(g) / ll(g0)
    }
  }
  pois <- ftv ~ age + lwt
  bin <- low ~ age + lwt
  # fixest 0.14.2 leaves the offset out of its null model and weights a
  # binomial null on weights its log-likelihood rounds: its own "pr2" is
  # -0.08, -0.24, 0.18, 0.13 and 0.025 for the five fits below, where the
  # glm gives 0.031, 0.038, 0.034, 0.031 and 0.024. Measured gap between
  # the value of the frame and the glm: 3e-11 at most (Windows, R 4.6.2).
  cases <- list(
    list(
      fixest::fepois(pois, d, offset = ~lo),
      twin(pois, stats::poisson(), off = d$lo)
    ),
    list(
      fixest::fepois(ftv ~ age + lwt | race, d, weights = ~wf, offset = ~lo),
      twin(ftv ~ age + lwt + race, stats::poisson(), d$wf, d$lo)
    ),
    list(
      fixest::feglm(bin, d, family = "binomial", weights = ~wf),
      twin(bin, stats::binomial(), d$wf)
    ),
    list(
      fixest::feglm(bin, d, family = "binomial", weights = ~wf, offset = ~lo),
      twin(bin, stats::binomial(), d$wf, d$lo)
    ),
    list(
      fixest::feglm(
        bin,
        d,
        family = stats::binomial("probit"),
        weights = ~wf,
        offset = ~lo
      ),
      twin(bin, stats::binomial("probit"), d$wf, d$lo)
    ),
    # The maximum-likelihood estimators, which take an offset too.
    list(
      fixest::femlm(pois, d, offset = ~lo),
      twin(pois, stats::poisson(), off = d$lo)
    ),
    list(
      fixest::femlm(bin, d, family = "logit", offset = ~lo),
      twin(bin, stats::binomial(), off = d$lo)
    )
  ) |>
    suppressWarnings()
  for (case in cases) {
    expect_equal(shown(case[[1L]]), case[[2L]], tolerance = 1e-6)
    expect_gt(shown(case[[1L]]), 0.01)
  }
  # A negative binomial fit: the null model of MASS::glm.nb(), the
  # constant and the offset with theta estimated again (fixest's own:
  # -0.07 for 0.02; measured gap with the glm.nb 1e-16).
  nb <- fixest::fenegbin(pois, d, offset = ~lo)
  g <- MASS::glm.nb(ftv ~ age + lwt + offset(lo), d)
  g0 <- MASS::glm.nb(ftv ~ 1 + offset(lo), d)
  expect_equal(shown(nb), 1 - ll(g) / ll(g0), tolerance = 1e-6)
  # The same number as the glm of the table, one path against the other
  # (measured gap 2e-16).
  expect_equal(shown(nb), shown(g), tolerance = 1e-6)
  d$ww <- d$wf
  gb <- suppressWarnings(
    stats::glm(bin, stats::binomial(), d, weights = ww, offset = lo)
  )
  expect_equal(shown(cases[[4L]][[1L]]), shown(gb), tolerance = 1e-6)
})

test_that("a fixest fit without weights or offset keeps fixest's McFadden R-squared", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  own <- function(fit) {
    as.numeric(fixest::fitstat(fit, "pr2", simplify = TRUE))
  }
  shown <- function(fit) {
    as_regression_frame(fit)$info$fit_stats$pseudo_r2_mcfadden
  }
  fits <- list(
    fixest::fepois(ftv ~ age + lwt, d),
    fixest::femlm(ftv ~ age + lwt, d),
    fixest::feglm(low ~ age + lwt, d, family = "binomial"),
    fixest::fenegbin(ftv ~ age + lwt, d),
    # A lean fit keeps the value: fixest computed it at the fit.
    fixest::fepois(ftv ~ age + lwt, d, lean = TRUE)
  )
  for (fit in fits) {
    # The value is read from fixest: one number, not two computations.
    expect_equal(shown(fit), own(fit), tolerance = 1e-12)
  }
})

test_that("a lean fixest fit with weights or an offset has no McFadden R-squared", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  d$lo <- log(1 + (seq_len(nrow(d)) %% 7))
  # A lean fit keeps neither its fitted values nor its weights. fixest's
  # own value is the wrong one: no value rather than that one.
  fits <- list(
    fixest::fepois(ftv ~ age + lwt, d, weights = ~w, lean = TRUE),
    fixest::fepois(ftv ~ age + lwt, d, offset = ~lo, lean = TRUE),
    fixest::fenegbin(ftv ~ age + lwt, d, offset = ~lo, lean = TRUE)
  )
  for (fit in fits) {
    st <- as_regression_frame(fit)$info$fit_stats
    expect_true(is.na(st$pseudo_r2_mcfadden))
    expect_null(st$pseudo_r2)
  }
})

test_that("femlm, fenegbin and feNmlm fits called with weights are refused: fixest ignores them", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  # fixest warns at the fit that `weights` is not an argument of these
  # functions, and fits the model without them.
  f <- suppressWarnings(fixest::femlm(ftv ~ age + lwt, d, weights = ~w))
  f0 <- fixest::femlm(ftv ~ age + lwt, d)
  # Sentinel (fixest 0.14.2): the two fits are one, measured gap 0. A
  # weighted fit would differ by 0.25 on the intercept.
  if (!isTRUE(all.equal(stats::coef(f), stats::coef(f0), tolerance = 1e-8))) {
    skip(
      "fixest now weights a femlm fit: lift .fixest_refuse_ignored_weights()."
    )
  }
  expect_error(
    table_regression(f),
    "ignores `weights`",
    class = "spicy_unsupported"
  )
  expect_error(
    as_regression_frame(f),
    "fixest::fepois()",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  # A table of several models names the refusal too.
  expect_error(
    table_regression(list(f0, f)),
    "ignores `weights`",
    class = "spicy_unsupported"
  )
  # A lean fit drops the weights and keeps them in its call.
  lean <- suppressWarnings(
    fixest::femlm(ftv ~ age + lwt, d, weights = ~w, lean = TRUE)
  )
  expect_null(lean[["weights"]])
  expect_error(
    table_regression(lean),
    "ignores `weights`",
    class = "spicy_unsupported"
  )
  # Each family names the function that fits its weighted model.
  cases <- list(
    list(
      fixest::femlm(low ~ age + lwt, d, family = "logit", weights = ~w),
      "`fixest::feglm()` and `family = \"binomial\"`"
    ),
    list(
      fixest::femlm(bwt ~ age + lwt, d, family = "gaussian", weights = ~w),
      "`fixest::feols()`"
    ),
    list(
      fixest::fenegbin(ftv ~ age + lwt, d, weights = ~w),
      "`MASS::glm.nb()`, which"
    ),
    list(
      fixest::fenegbin(ftv ~ age + lwt | race, d, weights = ~w),
      "`MASS::glm.nb()` and the fixed effects as factors"
    )
  ) |>
    suppressWarnings()
  for (case in cases) {
    expect_error(
      table_regression(case[[1L]]),
      case[[2L]],
      fixed = TRUE,
      class = "spicy_unsupported"
    )
  }
  # feNmlm() has no weighted counterpart: the one remedy is the fit
  # without weights.
  nl <- suppressWarnings(fixest::feNmlm(
    ftv ~ 1,
    d,
    NL.fml = ~ a * age + b * lwt,
    NL.start = list(a = 0, b = 0),
    weights = ~w
  ))
  expect_error(
    table_regression(nl),
    "no weighted version",
    class = "spicy_unsupported"
  )
})

test_that("the remedies named for these fits give the table of a weighted model", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  d$ww <- d$w
  shown <- function(fit) {
    paste(capture.output(print(table_regression(fit))), collapse = "\n")
  }
  weighted <- list(
    fixest::fepois(ftv ~ age + lwt, d, weights = ~w),
    fixest::feglm(low ~ age + lwt, d, family = "binomial", weights = ~w),
    fixest::feols(bwt ~ age + lwt, d, weights = ~w)
  )
  for (fit in weighted) {
    expect_match(shown(fit), "Weights: w.", fixed = TRUE)
  }
  # The negative binomial model of MASS, the fixed effects as a factor.
  expect_match(
    shown(MASS::glm.nb(ftv ~ age + lwt, d, weights = ww)),
    "Weights: ww.",
    fixed = TRUE
  )
  expect_match(
    shown(MASS::glm.nb(ftv ~ age + lwt + race, d, weights = ww)),
    "Weights: ww.",
    fixed = TRUE
  )
  # Without weights the fit is tabulated.
  f0 <- fixest::femlm(ftv ~ age + lwt, d)
  expect_s3_class(as_regression_frame(f0), "spicy_regression_frame")
  expect_no_match(shown(f0), "Weights:", fixed = TRUE)
})

test_that("a fixest GLM of a continuous family has the deviance R-squared of the glm", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  d$lo <- log(1 + (seq_len(nrow(d)) %% 7) / 50)
  shown <- function(fit) {
    unlist(as_regression_frame(fit)$info$fit_stats[c(
      "pseudo_r2_mcfadden",
      "r2_deviance"
    )])
  }
  f <- bwt ~ age + lwt
  for (fam in list(
    stats::gaussian(),
    stats::Gamma("log"),
    stats::inverse.gaussian("log")
  )) {
    fit <- fixest::feglm(f, d, family = fam)
    twin <- stats::glm(f, fam, d)
    expect_equal(shown(fit), shown(twin), tolerance = 1e-6)
    expect_true(is.finite(shown(fit)[["r2_deviance"]]))
    # Weights and an offset: the null model keeps both.
    fit <- fixest::feglm(f, d, family = fam, weights = ~wf, offset = ~lo)
    twin <- stats::glm(f, fam, d, weights = wf, offset = lo)
    expect_equal(shown(fit), shown(twin), tolerance = 1e-6)
  }
  # femlm() names its family with a word.
  expect_equal(
    shown(fixest::femlm(f, d, family = "gaussian")),
    shown(stats::glm(f, stats::gaussian(), d)),
    tolerance = 1e-6
  )
  # A lean fit does not keep its fitted values.
  lean <- fixest::feglm(f, d, family = stats::Gamma("log"), lean = TRUE)
  expect_true(all(is.na(shown(lean))))
})

test_that("the default R-squared row of a fixest GLM follows its family", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("MASS")
  d <- .fxw_data()
  gam <- fixest::feglm(bwt ~ age + lwt | race, d, family = stats::Gamma("log"))
  poi <- fixest::fepois(ftv ~ age + lwt | race, d)
  rows <- function(...) {
    out <- capture.output(print(table_regression(...)))
    regmatches(out, regexpr("R\u00b2 \\([A-Za-z]+\\)", out))
  }
  expect_identical(rows(gam), "R\u00b2 (deviance)")
  expect_identical(rows(poi), "R\u00b2 (McFadden)")
  expect_identical(
    rows(list(poi, gam)),
    c("R\u00b2 (McFadden)", "R\u00b2 (deviance)")
  )
  err <- expect_error(
    table_regression(gam, show_fit_stats = "pseudo_r2_mcfadden"),
    class = "spicy_invalid_input"
  )
  expect_match(conditionMessage(err), "\"r2_deviance\"", fixed = TRUE)
  expect_error(
    table_regression(poi, show_fit_stats = "r2_deviance"),
    class = "spicy_invalid_input"
  )
})

test_that("a row of weight 0 that fixest leaves out is not a row with a missing value", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  d <- mtcars
  d$hp[1:3] <- NA
  d$qsec[10:14] <- NA
  d$carb[8] <- NA
  # Rows 3 to 6 weigh 0: one of them has no `hp`, none another gap.
  d$w <- rep(c(1, 2), 16)
  d$w[3:6] <- 0
  d$id <- rep(1:8, each = 4)
  d$t <- rep(1:4, 8)
  d$lagged <- ifelse(d$t == 1, NA, c(NA, d$hp[-32]))
  fit <- function(...) fixest::feols(..., weights = ~w, notes = FALSE)
  expect_match(
    attr(table_regression(fit(mpg ~ hp + wt, d)), "note"),
    "Rows with missing values removed: 3.",
    fixed = TRUE
  )
  # lm() keeps the rows of weight 0 in its frame, and removes those where a
  # variable is missing.
  as_lm <- function(...) length(stats::na.action(stats::lm(..., weights = w)))
  both <- function(fit, lm) expect_identical(.n_rows_missing(fit), lm)
  both(fit(mpg ~ hp + wt, d), as_lm(mpg ~ hp + wt, d))
  both(fit(mpg ~ wt, d), as_lm(mpg ~ wt, d))
  both(fit(mpg ~ hp + wt | cyl, d), as_lm(mpg ~ hp + wt + cyl, d))
  both(fit(mpg ~ wt | cyl[hp], d), as_lm(mpg ~ wt + cyl:hp, d))
  both(fit(mpg ~ wt | qsec ~ hp, d), as_lm(mpg ~ wt + qsec + hp, d))
  both(fit(mpg ~ hp, d, subset = ~ wt > 2.7), as_lm(mpg ~ hp, d[d$wt > 2.7, ]))
  both(fit(mpg ~ l(hp), d, panel.id = ~ id + t), as_lm(mpg ~ lagged, d))
  both(fixest::feols(mpg ~ hp, d, weights = d$w, notes = FALSE), 3L)
  both(fixest::fepois(carb ~ hp, d, weights = ~w, notes = FALSE), 4L)
  # The second fit of several leaves out the rows without its own response.
  both(fit(c(mpg, qsec) ~ hp, d)[[2L]], as_lm(qsec ~ hp, d))
  # The record of a sample of `split` holds the rows of the other samples too.
  expect_true(is.na(.n_rows_missing(fit(mpg ~ hp, d, split = ~am)[[1L]])))
  # Nothing tells the weights apart once the data have changed or are gone.
  weighted <- fixest::feols(mpg ~ hp, d, weights = ~w, notes = FALSE)
  both(weighted, 3L)
  full <- d
  d$w <- rev(d$w)
  expect_true(is.na(.n_rows_missing(weighted)))
  rm(d)
  expect_true(is.na(.n_rows_missing(weighted)))
  # The data of a `lean = TRUE` fit are looked for in the workspace.
  assign("d", full, envir = globalenv())
  withr::defer(rm(list = "d", envir = globalenv()))
  lean <- fixest::feols(mpg ~ hp, d, weights = ~w, notes = FALSE, lean = TRUE)
  expect_match(
    attr(table_regression(lean), "note"),
    "Rows with missing values removed: 3.",
    fixed = TRUE
  )
})
