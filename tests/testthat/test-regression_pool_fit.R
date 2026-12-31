# The fit statistics and the random part of a model fitted on imputed data
# sets (R/regression_pool.R).

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", ...)) {
    skip_if_not_installed(p)
  }
}

rubin_se <- function(q, se) {
  sqrt(colMeans(se^2) + (1 + 1 / nrow(q)) * apply(q, 2L, stats::var))
}

test_that("the R-squared of an lm standardizes before pooling", {
  skip_pool()
  # RSquaredMI::RsquareSP() 0.2.1 on the same fits: r_squared and r_adj.
  oracle <- list(
    list(quote(lm(y ~ x + w)), 0.355296265084243, 0.349855727236853),
    list(quote(lm(y ~ x + w + time)), 0.367298924751848, 0.35925611447327)
  )
  for (o in oracle) {
    fits <- pool_fits(o[[1L]])
    tab <- table_regression(fits)
    gl <- broom::glance(tab)
    expect_equal(gl$r.squared, o[[2L]], tolerance = 1e-8)
    expect_equal(gl$adj.r.squared, o[[3L]], tolerance = 1e-8)
    expect_match(
      attr(tab, "note"),
      "R\u00B2: standardization before pooling (van Ginkel 2020).",
      fixed = TRUE
    )
    # Not the mean, and not that of the first data set.
    r2 <- vapply(fits$analyses, function(f) summary(f)$r.squared, 1)
    expect_gt(abs(gl$r.squared - mean(r2)), 1e-6)
    expect_gt(abs(gl$r.squared - r2[1L]), 1e-6)
  }
  tab <- table_regression(fits, show_fit_stats = "nobs")
  expect_no_match(attr(tab, "note"), "R\u00B2", fixed = TRUE)
})

test_that("data sets that agree give the R-squared of summary(), any design", {
  skip_pool("splines")
  d <- pool_sets(1L)[[1L]]
  d$wt <- rep(c(0, 1, 2, 0.5), length.out = nrow(d))
  calls <- list(
    quote(lm(y ~ x * g)),
    quote(lm(y ~ splines::ns(x, 3) + g)),
    quote(lm(y ~ x + g, weights = wt)),
    quote(lm(y ~ 0 + x + g)),
    quote(lm(y ~ 0 + x, weights = wt)),
    quote(lm(y ~ x + I(2 * x) + g)),
    # A negative adjusted R-squared is shown as the ordinary table shows it.
    quote(lm(y ~ rev(w)))
  )
  for (cl in calls) {
    one <- summary(eval(cl, d, globalenv()))
    gl <- broom::glance(table_regression(pool_fits(cl, rep(list(d), 3L))))
    expect_equal(gl$r.squared, one$r.squared, tolerance = 1e-10)
    expect_equal(gl$adj.r.squared, one$adj.r.squared, tolerance = 1e-10)
  }
  expect_lt(gl$adj.r.squared, 0)
})

test_that("an R-squared without a rule is left out, with its reason", {
  skip_pool()
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(lm(y ~ x + offset(w))), sets)
  for (stats in list(NULL, "r2")) {
    tab <- table_regression(fits, show_fit_stats = stats)
    expect_match(
      attr(tab, "note"),
      "R\u00B2 not shown: the pooling rule does not hold for a model with an offset.",
      fixed = TRUE
    )
  }
  expect_no_match(attr(tab, "note"), "before pooling", fixed = TRUE)
  sets[[2L]]$x[1:9] <- NA
  fits <- pool_fits(quote(lm(y ~ x)), sets)
  expect_warning(
    tab <- table_regression(fits, show_fit_stats = c("r2", "adj_r2")),
    class = "spicy_caveat"
  )
  expect_true(is.na(broom::glance(tab)$adj.r.squared))
  expect_false(is.na(broom::glance(tab)$r.squared))
  expect_match(attr(tab, "note"), "Adjusted R\u00B2 not shown", fixed = TRUE)
})

test_that("the fixed effects of a mixed model are pooled, lmerTest or not", {
  skip_pool("lme4", "lmerTest")
  # A random part away from the boundary for the logit too.
  sets <- lapply(pool_sets(), function(d) transform(d, z = as.integer(y > 0)))
  calls <- list(
    lmerMod = quote(lme4::lmer(y ~ x + g + (1 | id))),
    lmerModLmerTest = quote(lmerTest::lmer(y ~ x + g + (1 | id))),
    glmerMod = quote(lme4::glmer(z ~ x + g + (1 | id), family = binomial))
  )
  expect_setequal(c(names(calls), names(pool_calls())), .REG_MI_CLASSES)
  for (cl in names(calls)) {
    fits <- pool_fits(calls[[cl]], sets)
    rows <- pool_rows(table_regression(fits))
    get <- function(col) {
      t(vapply(
        fits$analyses,
        function(f) coef(summary(f))[, col],
        numeric(4)
      ))
    }
    q <- get("Estimate")
    se <- get("Std. Error")
    expect_equal(rows$estimate, unname(colMeans(q)), tolerance = 1e-10)
    expect_equal(rows$std.error, unname(rubin_se(q, se)), tolerance = 1e-8)
    lambda <- 1 - colMeans(se^2) / rows$std.error^2
    df <- 4 / lambda^2
    if (cl == "lmerModLmerTest") {
      nu <- colMeans(get("df"))
      obs <- (nu + 1) / (nu + 3) * nu * (1 - lambda)
      df <- df * obs / (df + obs)
    }
    expect_equal(rows$df, unname(df), tolerance = 1e-6, info = cl)
  }
})

test_that("a mixed model matches mice::pool()", {
  skip_pool("lme4", "broom.mixed")
  fits <- pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id))))
  ref <- mice::pool(fits, dfcom = 200)$pooled
  rows <- pool_rows(table_regression(fits, df = 200))
  ref <- ref[match(rows$term, ref$term), ]
  expect_equal(rows$estimate, ref$estimate, tolerance = 1e-10)
  expect_equal(rows$std.error, sqrt(ref$t), tolerance = 1e-10)
  expect_equal(rows$df, ref$df, tolerance = 1e-8)
})

test_that("the random part is the mean of the variances, and its ICC", {
  skip_pool("lme4")
  sets <- pool_sets()
  fits <- pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id))), sets)
  tab <- table_regression(fits)
  td <- as.data.frame(broom::tidy(tab))
  vc <- td[td$estimate_type == "vc", ]
  v <- vapply(
    fits$analyses,
    function(f) as.data.frame(lme4::VarCorr(f))$vcov,
    numeric(2)
  )
  expect_equal(vc$estimate, sqrt(rowMeans(v)), tolerance = 1e-8)
  expect_true(all(is.na(vc$std.error)))
  expect_match(
    attr(tab, "note"),
    paste(
      "SE and CI of the random-effect variance components unavailable:",
      "they are averages over the imputed data sets."
    ),
    fixed = TRUE
  )
  gl <- broom::glance(tab)
  expect_equal(gl$icc, rowMeans(v)[1L] / sum(rowMeans(v)), tolerance = 1e-8)
  expect_true(is.na(gl$AIC))
  expect_true(is.na(gl$r.squared.marginal))
  # Without missing information, the ordinary table but the SE of the
  # random part.
  same <- table_regression(
    pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id))), rep(sets[1L], 3L)),
    show_fit_stats = c("nobs", "n_groups", "icc"),
    show_columns = c("b", "p")
  )
  one <- table_regression(
    fits$analyses[[1L]],
    show_fit_stats = c("nobs", "n_groups", "icc"),
    show_columns = c("b", "p")
  )
  expect_equal(as.data.frame(same), as.data.frame(one), ignore_attr = TRUE)

  # The logit link: the ICC on its latent variance.
  fits <- pool_fits(
    quote(lme4::glmer(z ~ x + (1 | id), family = binomial)),
    lapply(sets, function(d) transform(d, z = as.integer(y > 0)))
  )
  v <- vapply(fits$analyses, function(f) lme4::VarCorr(f)$id[1L], 1)
  expect_equal(
    broom::glance(table_regression(fits))$icc,
    mean(v) / (mean(v) + pi^2 / 3),
    tolerance = 1e-6
  )
})

test_that("the correlation of random slopes is that of the mean covariance", {
  skip_pool("lme4")
  sets <- lapply(pool_sets(3L), function(d) {
    k <- as.integer(d$id)
    transform(d, y = y + sin(k) * 2 + x * (cos(k) + sin(k)))
  })
  fits <- pool_fits(quote(lme4::lmer(y ~ x + (x | id))), sets)
  tab <- table_regression(fits)
  td <- as.data.frame(broom::tidy(tab))
  vc <- td[td$estimate_type == "vc", ]
  S <- Reduce(
    `+`,
    lapply(fits$analyses, function(f) {
      matrix(lme4::VarCorr(f)$id, 2L)
    })
  ) /
    3
  expect_equal(vc$estimate[1:2], sqrt(diag(S)), tolerance = 1e-8)
  expect_equal(vc$estimate[3L], stats::cov2cor(S)[1L, 2L], tolerance = 1e-8)
  # No single ICC with a random slope.
  expect_true(is.na(broom::glance(tab)$icc))
})

test_that("a mixed model fitted at the boundary in some data sets says so", {
  skip_pool("lme4")
  sets <- pool_sets(3L)
  sets[[2L]]$y <- sets[[2L]]$y - stats::ave(sets[[2L]]$y, sets[[2L]]$id)
  fits <- suppressMessages(pool_fits(quote(lme4::lmer(y ~ w + (1 | id))), sets))
  expect_warning(
    tab <- table_regression(fits),
    "Singular fit in 1 of 3 imputed data sets",
    class = "spicy_caveat"
  )
  expect_match(attr(tab, "note"), "Singular fit in 1 of the 3", fixed = TRUE)
})

test_that("the terms of a mixed model are tested by D1", {
  skip_pool("lme4", "mitml")
  sets <- pool_sets()
  full <- pool_fits(quote(lme4::lmer(y ~ x + g + (1 | id), REML = FALSE)), sets)
  null <- pool_fits(quote(lme4::lmer(y ~ x + (1 | id), REML = FALSE)), sets)
  ref <- mitml::testModels(full$analyses, null$analyses, method = "D1")$test
  for (type in c("II", "III")) {
    tab <- table_regression(
      full,
      show_columns = c("b", "partial_f"),
      partial_type = type
    )
    td <- as.data.frame(broom::tidy(tab))
    got <- td[td$estimate_type == "partial_f" & td$term == "gb", ]
    expect_equal(got$statistic, ref[[1L, 1L]], tolerance = 1e-8, info = type)
    expect_equal(got$df.residual, ref[[1L, 3L]], tolerance = 1e-8, info = type)
  }
})

test_that("a model of one coefficient is pooled", {
  skip_pool()
  fits <- pool_fits(quote(lm(y ~ 0 + x)), pool_sets())
  row <- pool_rows(table_regression(fits))
  p <- mice::pool(fits)$pooled
  expect_equal(row$estimate, p$estimate, tolerance = 1e-10)
  expect_equal(row$std.error, sqrt(p$t), tolerance = 1e-10)
})

test_that("the theta of a negative-binomial model is that of no data set", {
  skip_pool("lme4", "MASS")
  sets <- pool_sets(2L)
  fits <- Map(
    function(d, theta) {
      lme4::glmer(
        count ~ x + (1 | half),
        data = d,
        family = MASS::negative.binomial(theta)
      )
    },
    lapply(sets, function(d) {
      d$half <- factor(rep(1:6, length.out = nrow(d)))
      d$count <- d$count * as.integer(d$half)
      d
    }),
    c(1.25, 1.75)
  )
  tab <- table_regression(mice::as.mira(fits), exponentiate = TRUE)
  one <- table_regression(fits[[1L]], exponentiate = TRUE)
  expect_identical(attr(tab, "title"), attr(one, "title"))
  expect_true("IRR" %in% names(as.data.frame(tab)))
  expect_no_match(attr(tab, "note"), "1.25", fixed = TRUE)
})

test_that("a warning of the fits is given once, with the data sets it is about", {
  skip_pool()
  sets <- pool_sets(3L)
  for (k in 1:3) {
    sets[[k]]$one <- as.numeric(seq_len(240L) == 1L)
  }
  # In the second data set the dummy stands for two rows.
  part <- sets
  part[[2L]]$one[2L] <- 1
  all <- capture_warnings(
    table_regression(pool_fits(quote(lm(y ~ x + one)), sets), vcov = "HC1")
  )
  expect_length(all, 1L)
  expect_match(all, "has a leverage of 1", fixed = TRUE)
  expect_no_match(all, "imputed data sets", fixed = TRUE)
  some <- capture_warnings(
    table_regression(pool_fits(quote(lm(y ~ x + one)), part), vcov = "HC1")
  )
  expect_length(some, 1L)
  expect_match(some, "In 2 of 3 imputed data sets", fixed = TRUE)
})
