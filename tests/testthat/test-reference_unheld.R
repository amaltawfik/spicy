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

# ---- The mark of the reference ---------------------------------------------

# The rows of `g` in the table of `fit`, the coefficients then the AME.
unheld_rows <- function(fit, columns = "b") {
  rows <- as.data.frame(
    table_regression(fit, show_columns = columns, output = "long")
  )
  rows[grepl("^g[a-d]$", rows$term), ]
}

# `d` takes the mark: the coefficients of `b` and `c` are those of `kept`, the
# model on the rows held with `d` as reference. `a` has no estimate, or no
# row when `row` is FALSE.
expect_reference_d <- function(fit, kept, row = TRUE, tolerance = 1e-6) {
  rows <- unheld_rows(fit)
  rows <- rows[rows$estimate_type == "B", ]
  expect_gt(nrow(rows), 0L)
  expect_identical(rows$term[rows$is_reference], "gd")
  own <- unheld_rows(kept)
  own <- own[own$estimate_type == "B", ]
  expect_identical(own$term[own$is_reference], "gd")
  at <- function(r) r$estimate[match(c("gb", "gc"), r$term)]
  expect_false(anyNA(at(own)))
  expect_equal(at(rows), at(own), tolerance = tolerance)
  expect_identical("ga" %in% rows$term, row)
  expect_true(all(is.na(rows$estimate[rows$term == "ga"])))
}

test_that("the reference of an lm is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("survey")
  skip_if_not_installed("broom")
  d <- unheld_data()
  kept <- stats::lm(api00 ~ g + ell, unheld_kept(d))
  fit <- stats::lm(api00 ~ g + ell, d, weights = w)
  expect_reference_d(fit, kept)
  # The AME go with the coefficients.
  ame <- unheld_rows(fit, c("b", "ame"))
  ame <- ame[ame$estimate_type == "ame", ]
  expect_identical(ame$term[ame$is_reference], "gd")
  expect_equal(
    ame$estimate[match(c("gb", "gc"), ame$term)],
    unname(stats::coef(kept)[c("gb", "gc")])
  )
  # The printed table and its note.
  tab <- table_regression(fit, show_columns = c("b", "ame"))
  out <- capture.output(print(tab))
  expect_length(grep("d (ref.)", out, fixed = TRUE), 1L)
  expect_length(grep("a (ref.)", out, fixed = TRUE), 0L)
  expect_match(attr(tab, "note"), "Rank-deficient model", fixed = TRUE)
  # The other outputs.
  data <- table_regression(fit, output = "data.frame")
  expect_identical(
    data$.row_role[match(c("a", "d"), data$level)],
    c("level", "reference")
  )
  # broom drops the rows without an estimate.
  tidied <- as.data.frame(broom::tidy(tab))
  expect_setequal(tidied$factor_level[!is.na(tidied$factor_level)], c("b", "c"))
  s <- as_structured(tab)
  at <- match(c("a", "d"), s$body$.level)
  expect_identical(s$body$.row_role[at], c("level", "reference"))
  for (column in c("B", "AME")) {
    expect_identical(
      s$cell_status[[column]][at],
      c("undefined", "reference")
    )
  }
})

test_that("the reference of a glm is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- unheld_data()
  expect_reference_d(
    stats::glm(award ~ g + ell, stats::binomial(), d, weights = w),
    stats::glm(award ~ g + ell, stats::binomial(), unheld_kept(d))
  )
})

test_that("the reference of an lm_robust is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("estimatr")
  d <- unheld_data()
  expect_reference_d(
    estimatr::lm_robust(api00 ~ g + ell, d, weights = w),
    estimatr::lm_robust(api00 ~ g + ell, unheld_kept(d))
  )
})

test_that("the reference of a feols is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("fixest")
  skip_if_not_installed("marginaleffects")
  d <- unheld_data()
  feols <- function(...) suppressMessages(fixest::feols(...))
  kept <- feols(api00 ~ g + ell, unheld_kept(d))
  # fixest gives no row to a coefficient it drops.
  expect_reference_d(
    feols(api00 ~ g + ell, d, weights = ~w),
    kept,
    row = FALSE
  )
  expect_reference_d(
    feols(api00 ~ g + ell, d[d$w > 0, ]),
    kept,
    row = FALSE
  )
  # No reference without a constant.
  fits <- list(
    feols(api00 ~ 0 + g + ell, d, weights = ~w),
    feols(api00 ~ 0 + g + ell, d[d$w > 0, ])
  )
  for (fit in fits) {
    rows <- unheld_rows(fit)
    expect_setequal(rows$term, c("gb", "gc", "gd"))
    expect_false(any(rows$is_reference))
    hand <- stats::coef(fit)[c("gc", "gd")] - stats::coef(fit)[["gb"]]
    expect_equal(unheld_ame(fit), hand, tolerance = 1e-6)
  }
})

test_that("the reference of a svyglm is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- unheld_data()
  raked <- unheld_raked(d)
  kept <- unheld_kept(d)
  kept$wt <- stats::weights(raked)[d$w > 0]
  expect_reference_d(
    suppressWarnings(survey::svyglm(api00 ~ g + ell, subset(raked, g != "a"))),
    stats::lm(api00 ~ g + ell, kept, weights = wt)
  )
})

test_that("the reference of a coxph is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  d <- unheld_data()
  # coxph() and survreg() keep the levels of the data without a row.
  expect_reference_d(
    survival::coxph(
      survival::Surv(1000 - api00, award) ~ g + ell,
      d[d$w > 0, ]
    ),
    survival::coxph(
      survival::Surv(1000 - api00, award) ~ g + ell,
      unheld_kept(d)
    )
  )
})

test_that("the reference of a survreg is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  d <- unheld_data()
  expect_reference_d(
    survival::survreg(
      survival::Surv(1000 - api00, award) ~ g + ell,
      d[d$w > 0, ]
    ),
    survival::survreg(
      survival::Surv(1000 - api00, award) ~ g + ell,
      unheld_kept(d)
    ),
    tolerance = 1e-4
  )
})

test_that("the reference of a polr is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("MASS")
  d <- unheld_data()
  # The levels without observations have no row, and no note.
  fit <- suppressWarnings(
    MASS::polr(grade ~ g + ell, d[d$w > 0, ], Hess = TRUE)
  )
  expect_reference_d(
    fit,
    MASS::polr(grade ~ g + ell, unheld_kept(d), Hess = TRUE),
    row = FALSE,
    tolerance = 1e-3
  )
  note <- attr(table_regression(fit), "note")
  expect_no_match(note, "Rank-deficient", fixed = TRUE)
})

test_that("the reference of a svyolr is the level its fit dropped", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  d <- unheld_data()
  design <- survey::svydesign(ids = ~dnum, weights = ~pw, data = d, fpc = ~fpc)
  fit <- suppressWarnings(
    survey::svyolr(grade ~ g + ell, subset(design, g != "a"))
  )
  expect_reference_d(
    fit,
    MASS::polr(grade ~ g + ell, unheld_kept(d), Hess = TRUE),
    row = FALSE,
    tolerance = 1e-3
  )
  # The AME of each category have the same reference.
  ame <- unheld_rows(fit, c("b", "ame"))
  ame <- ame[ame$estimate_type == "ame", ]
  expect_identical(ame$term[ame$is_reference], rep("gd", 3L))
  expect_false(any(ame$term == "ga"))
})

test_that("a level that is not the one reference left takes no mark", {
  skip_on_cran()
  skip_if_not_installed("survey")
  d <- unheld_data()
  marked <- function(fit) {
    rows <- unheld_rows(fit)
    expect_gt(nrow(rows), 0L)
    rows$term[rows$is_reference]
  }
  # Two levels held without a coefficient.
  d$in_c <- as.numeric(d$g == "c")
  fit <- stats::lm(api00 ~ in_c + g + ell, d, weights = w)
  expect_identical(
    names(which(is.na(stats::coef(fit)))),
    c("gc", "gd")
  )
  expect_identical(marked(fit), "ga")
  # The factor in an interaction.
  expect_identical(
    marked(stats::lm(api00 ~ g * ell, d, weights = w)),
    "ga"
  )
  # No constant, and contrasts: no reference.
  fit <- stats::lm(api00 ~ 0 + g + ell, d, weights = w)
  expect_identical(marked(fit), character())
  fit <- stats::lm(
    api00 ~ g + ell,
    d,
    weights = w,
    contrasts = unheld_codings$sum
  )
  rows <- as.data.frame(table_regression(fit, output = "long"))
  expect_true("g3" %in% rows$term[is.na(rows$estimate)])
  expect_false(any(rows$is_reference))
  # The reference on one row of positive weight.
  one <- d
  one$w[which(one$g == "a")[1L]] <- 1
  fit <- stats::lm(api00 ~ g + ell, one, weights = w)
  expect_identical(marked(fit), "ga")
  # A coefficient dropped for another reason, the reference held.
  d <- unheld_data("none")
  d$in_d <- as.numeric(d$g == "d")
  fit <- stats::lm(api00 ~ in_d + g + ell, d)
  expect_true(is.na(stats::coef(fit)[["gd"]]))
  expect_identical(marked(fit), "ga")
})

test_that("a multinom without a held reference shows no inference for it", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- unheld_data()
  d$grade <- factor(d$grade, ordered = FALSE)
  columns <- c("b", "se", "p", "ci", "ame", "ame_se", "ame_p")
  fits <- list(
    "rows out" = nnet::multinom(grade ~ g + ell, d[d$w > 0, ], trace = FALSE),
    "weights 0" = nnet::multinom(
      grade ~ g + ell,
      d,
      weights = w,
      trace = FALSE
    )
  )
  for (how in names(fits)) {
    fit <- fits[[how]]
    # It drops no level.
    expect_false(anyNA(stats::coef(fit)))
    expect_warning(
      rows <- as.data.frame(
        table_regression(fit, show_columns = columns, output = "long")
      ),
      "No observation holds `a`, the reference level of `g`",
      class = "spicy_undefined_stat"
    )
    of_g <- grepl("g[b-d]$", rows$term)
    b <- rows[of_g & rows$estimate_type == "B", ]
    expect_identical(nrow(b), 6L)
    expect_false(anyNA(b$estimate))
    expect_true(all(is.na(b$std.error) & is.na(b$p.value) & is.na(b$conf.low)))
    ame <- rows[of_g & rows$estimate_type == "ame", ]
    expect_gt(nrow(ame), 0L)
    expect_true(all(is.na(ame$estimate) & is.na(ame$std.error)))
    # Nor the constant, the value at the reference.
    constant <- rows[grepl("(Intercept)", rows$term, fixed = TRUE), ]
    expect_length(constant$std.error, 2L)
    expect_true(all(is.na(constant$std.error)))
    # The other predictor keeps its own.
    ell <- rows[grepl("ell$", rows$term), ]
    expect_false(anyNA(ell$estimate) || anyNA(ell$std.error))
    expect_match(
      attr(suppressWarnings(table_regression(fit)), "note"),
      "one solution among others",
      fixed = TRUE,
      info = how
    )
  }
  # In an interaction, the slopes measured at the reference too.
  fit <- nnet::multinom(grade ~ g * ell + meals, d, weights = w, trace = FALSE)
  expect_warning(
    rows <- as.data.frame(
      table_regression(fit, show_columns = columns, output = "long")
    ),
    "the coefficients measured from it",
    class = "spicy_undefined_stat"
  )
  b <- rows[rows$estimate_type == "B" & !rows$is_reference, ]
  expect_identical(is.na(b$std.error), !grepl("meals$", b$term))
  ame <- rows[rows$estimate_type == "ame", ]
  expect_identical(
    unique(sub("^.*: ", "", ame$term[!is.na(ame$estimate)])),
    c("ell", "meals")
  )
  # The rows of weight 0 do not count in the rank, nor in the AIC.
  own <- nnet::multinom(grade ~ g + ell, unheld_kept(d), trace = FALSE)
  for (fit in fits) {
    aic <- as_regression_frame(fit)$info$fit_stats$aic
    expect_equal(aic, stats::AIC(own), tolerance = 1e-6)
  }
  # The reference held, another level without rows of positive weight.
  d <- unheld_data("c")
  d$grade <- factor(d$grade, ordered = FALSE)
  fit <- nnet::multinom(grade ~ g + ell, d, weights = w, trace = FALSE)
  expect_no_warning(
    rows <- as.data.frame(table_regression(fit, output = "long"))
  )
  expect_gt(min(rows$std.error[grepl("g[bd]$", rows$term)]), 0.1)
})

# ---- Another level of a multinom ---------------------------------------------

# nnet drops no level: the coefficient of one that no row of positive weight
# holds stays at 0, with a variance of 0.
unheld_multinom <- function(formula, data, ..., reltol = 1e-12) {
  args <- list(formula, data, trace = FALSE, reltol = reltol, maxit = 500)
  do.call(nnet::multinom, c(args, list(...)))
}

unheld_long <- function(fit, columns = c("b", "se", "ame", "ame_se")) {
  rows <- as.data.frame(
    table_regression(fit, show_columns = columns, output = "long")
  )
  rownames(rows) <- NULL
  rows[c("term", "estimate_type", "estimate", "std.error")]
}

test_that("a level no row of a multinom holds has a variance of exactly 0", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- unheld_data("c")
  d$grade <- factor(d$grade, ordered = FALSE)
  held <- d[d$w > 0, ]
  # Wherever the fit stops: the rounding of its variance follows.
  for (reltol in c(1e-8, 1e-10, 1e-14)) {
    how <- format(reltol)
    fit <- unheld_multinom(grade ~ g + ell, held, reltol = reltol)
    V <- .multinom_vcov(fit)
    lost <- grepl("gc$", rownames(V))
    expect_identical(sum(lost), 2L)
    expect_true(all(c(V[lost, ], V[, lost]) == 0), label = how)
    expect_true(all(diag(V)[!lost] > 0), label = how)
    expect_no_warning(rows <- unheld_long(fit))
    rows <- rows[!grepl("gc$", rows$term), ]
    rownames(rows) <- NULL
    kept <- unheld_multinom(grade ~ g + ell, droplevels(held), reltol = reltol)
    expect_equal(rows, unheld_long(kept), tolerance = 1e-3, info = how)
  }
})

test_that("a multinom has no estimate for a level no row holds", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- unheld_data("c")
  d$grade <- factor(d$grade, ordered = FALSE)
  held <- d[d$w > 0, ]
  kept <- unheld_multinom(grade ~ g + ell, droplevels(held))
  fits <- list(
    "rows out" = unheld_multinom(grade ~ g + ell, held),
    "weights 0" = unheld_multinom(grade ~ g + ell, d, weights = quote(w))
  )
  counts <- function(fit) {
    of <- as_regression_frame(fit)$info$fit_stats
    c(unlist(of[c("nobs", "log_lik", "aic", "bic")]), df = .df_residual(fit))
  }
  for (how in names(fits)) {
    fit <- fits[[how]]
    expect_no_warning(rows <- unheld_long(fit))
    lost <- grepl("gc$", rows$term)
    expect_identical(sum(lost), 5L)
    expect_true(all(is.na(rows$estimate[lost]) & is.na(rows$std.error[lost])))
    rows <- rows[!lost, ]
    rownames(rows) <- NULL
    expect_equal(rows, unheld_long(kept), tolerance = 1e-5, info = how)
    expect_equal(counts(fit), counts(kept), tolerance = 1e-6, info = how)
    note <- attr(table_regression(fit), "note")
    expect_match(note, "Rank-deficient model", fixed = TRUE)
    expect_no_match(note, "one solution among others", fixed = TRUE)
  }
  # A fit that keeps its Hessian is read without its data.
  fit <- unheld_multinom(grade ~ g + ell, held, Hess = TRUE)
  fit$call$data <- quote(gone)
  expect_equal(
    unheld_long(fit, c("b", "se")),
    unheld_long(fits[["rows out"]], c("b", "se")),
    tolerance = 1e-6
  )
  # The reference without a row too.
  d$w <- as.numeric(d$g %in% c("b", "d"))
  fit <- unheld_multinom(grade ~ g + ell, d, weights = quote(w))
  expect_warning(
    rows <- unheld_long(fit, c("b", "se")),
    "No observation holds `a`, the reference level of `g`",
    class = "spicy_undefined_stat"
  )
  rows <- rows[grepl("g[b-d]$", rows$term), ]
  expect_identical(is.na(rows$estimate), grepl("gc$", rows$term))
  expect_true(all(is.na(rows$std.error)))
})

test_that("such a level counts in no test of a multinom against a smaller one", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("nnet")
  skip_if_not_installed("broom")
  d <- unheld_data("c")
  d$grade <- factor(d$grade, ordered = FALSE)
  held <- d[d$w > 0, ]
  change <- function(data, weights = NULL, ...) {
    fits <- lapply(
      c(grade ~ ell, grade ~ ell + g),
      unheld_multinom,
      data,
      weights = weights
    )
    as.data.frame(broom::glance(
      table_regression(fits, nested = TRUE, show_columns = "b", ...)
    ))
  }
  want <- change(droplevels(held))
  expect_equal(want$df1.change, c(NA, 4))
  expect_equal(change(d, weights = quote(w)), want, tolerance = 1e-5)
  # The Wald test of the added coefficients.
  skip_if_not_installed("sandwich", "3.1-2")
  clustered <- function(data) {
    change(data, vcov = "CR1", cluster = list(data$dnum, data$dnum))
  }
  expect_no_warning(got <- clustered(held))
  expect_equal(got, clustered(droplevels(held)), tolerance = 1e-5)
})

test_that("a multinom has the rows of the glm beside an empty cell", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- unheld_data("none")
  d$poor <- factor(d$meals > 50, labels = c("no", "yes"))
  d$w <- as.numeric(!(d$g == "c" & d$poor == "yes"))
  logistic <- stats::glm(
    award ~ g * poor + ell,
    stats::binomial(),
    d,
    weights = w
  )
  expect_true(is.na(stats::coef(logistic)[["gc:pooryes"]]))
  d$award <- factor(d$award)
  rows <- unheld_long(
    unheld_multinom(award ~ g * poor + ell, d, weights = quote(w))
  )
  rows <- rows[startsWith(rows$term, "1: "), ]
  rows$term <- sub("^1: ", "", rows$term)
  want <- unheld_long(logistic)
  key <- function(rows) paste(rows$estimate_type, rows$term)
  expect_setequal(key(rows), key(want))
  rows <- rows[match(key(want), key(rows)), ]
  rownames(rows) <- NULL
  expect_equal(rows, want, tolerance = 1e-4)
})
