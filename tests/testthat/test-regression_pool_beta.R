# The standardized coefficients of a model fitted on imputed data sets
# (R/regression_pool.R): standardized in each data set, then pooled.

skip_pool <- function(...) {
  skip_on_cran()
  for (p in c("mice", "broom", ...)) {
    skip_if_not_installed(p)
  }
}

beta_rows <- function(tab) {
  td <- as.data.frame(broom::tidy(tab))
  td[td$estimate_type == "beta" & !is.na(td$estimate), ]
}

test_that("the pooled betas are those of mice on standardized variables", {
  skip_pool()
  sets <- pool_sets()
  fits <- pool_fits(quote(lm(y ~ x + w)), sets)
  got <- beta_rows(table_regression(fits, standardized = "refit"))
  got <- got[got$term != "(Intercept)", ]
  ref <- mice::pool(pool_fits(quote(lm(scale(y) ~ scale(x) + scale(w))), sets))
  ref <- ref$pooled[-1L, ]
  expect_equal(got$estimate, ref$estimate, tolerance = 1e-10)
  expect_equal(got$std.error, sqrt(ref$t), tolerance = 1e-10)
  expect_equal(got$df, ref$df, tolerance = 1e-8)
  half <- stats::qt(0.975, ref$df) * sqrt(ref$t)
  expect_equal(got$conf.low, ref$estimate - half, tolerance = 1e-8)
  # The betas of RSquaredMI::RsquareSP() 0.2.1 on the same fits.
  expect_equal(
    got$estimate,
    c(0.598528746378603, 0.03491796131389),
    tolerance = 1e-8
  )
})

test_that("data sets that agree give the ordinary betas, in every mode", {
  skip_pool("MASS", "lme4")
  d <- pool_sets(1L)[[1L]]
  same <- rep(list(d), 3L)
  calls <- list(
    list(quote(lm(y ~ x + g)), c("refit", "posthoc", "basic", "smart")),
    list(
      quote(glm(z ~ x + g, family = binomial)),
      c("refit", "posthoc", "basic", "smart", "pseudo")
    ),
    list(quote(MASS::glm.nb(count ~ x + g)), "refit"),
    list(quote(lme4::lmer(y ~ x + g + (1 | id))), "refit"),
    list(quote(lme4::glmer(z ~ x + g + (1 | id), family = binomial)), "refit")
  )
  for (cl in calls) {
    one <- eval(cl[[1L]], d, globalenv())
    fits <- pool_fits(cl[[1L]], same)
    for (method in cl[[2L]]) {
      tab <- function(x) {
        table_regression(
          x,
          standardized = method,
          show_columns = c("b", "beta", "se", "ci", "p"),
          show_re = FALSE,
          show_fit_stats = "nobs"
        )
      }
      a <- tab(fits)
      b <- tab(one)
      info <- paste(deparse1(cl[[1L]]), method)
      ra <- beta_rows(a)
      rb <- beta_rows(b)
      expect_gt(nrow(rb), 0L)
      cols <- c("term", "estimate", "std.error", "conf.low", "conf.high")
      cols <- c(cols, "statistic", "p.value")
      expect_equal(ra[cols], rb[cols], tolerance = 1e-8, info = info)
      expect_equal(
        as.data.frame(a),
        as.data.frame(b),
        ignore_attr = TRUE,
        info = info
      )
      # The note defines beta by the method, as the ordinary one.
      gloss <- regmatches(
        attr(b, "note"),
        regexpr("standardized coefficient \\([^;]*;", attr(b, "note"))
      )
      expect_length(gloss, 1L)
      expect_match(attr(a, "note"), gloss, fixed = TRUE, info = info)
    }
  }
})

test_that("every number of a pooled beta comes from all the data sets", {
  skip_pool()
  sets <- pool_sets()
  other <- sets
  for (k in 2:5) {
    other[[k]]$x <- other[[k]]$x * 1.3 + other[[k]]$w
    other[[k]]$g <- rev(other[[k]]$g)
  }
  num <- c("estimate", "std.error", "conf.low", "conf.high", "statistic")
  num <- c(num, "df", "p.value")
  for (cl in list(
    quote(lm(y ~ x + g)),
    quote(glm(z ~ x + g, family = binomial))
  )) {
    for (method in c("refit", "basic")) {
      a <- beta_rows(table_regression(
        pool_fits(cl, sets),
        standardized = method
      ))
      b <- beta_rows(table_regression(
        pool_fits(cl, other),
        standardized = method
      ))
      expect_gt(nrow(a), 2L)
      expect_true(all(as.matrix(a[num]) != as.matrix(b[num])))
    }
  }
})

test_that("the betas follow the robust variance and a mitml.result", {
  skip_pool("mitml", "sandwich")
  sets <- pool_sets(3L)
  fits <- pool_fits(quote(lm(y ~ x + w)), sets)
  got <- beta_rows(table_regression(
    fits,
    standardized = "posthoc",
    vcov = "HC3"
  ))
  sc <- vapply(sets, function(d) c(sd(d$x), sd(d$w)) / sd(d$y), numeric(2))
  q <- vapply(fits$analyses, function(f) coef(f)[-1L], numeric(2)) * sc
  u <- vapply(
    fits$analyses,
    function(f) diag(sandwich::vcovHC(f, "HC3"))[-1L],
    numeric(2)
  )
  se <- sqrt(rowMeans(u * sc^2) + 4 / 3 * apply(q, 1L, stats::var))
  expect_equal(got$estimate, unname(rowMeans(q)), tolerance = 1e-10)
  expect_equal(got$std.error, unname(se), tolerance = 1e-10)
  mitml <- structure(fits$analyses, class = c("mitml.result", "list"))
  again <- beta_rows(table_regression(
    mitml,
    standardized = "posthoc",
    vcov = "HC3"
  ))
  expect_equal(again, got)
})

test_that("a class without standardized coefficients keeps its refusal", {
  skip_pool("MASS")
  fits <- pool_fits(pool_calls()$polr, pool_sets(3L))
  expect_error(
    table_regression(fits, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
})
