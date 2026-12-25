# Coverage of the term-level tests of coxph, survreg, tobit and polr fits
# (R/regression_partial.R) and of the change rows of nested models
# (R/regression_nested.R), cycle 0.15. Each test pins a value, a reason or
# a condition.

# The warnings of `expr`, muffled, as their messages.
.cov015_warnings <- function(expr) {
  msgs <- character(0)
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      msgs <<- c(msgs, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = msgs)
}

# ---- Type III tests of a coxph fit -----------------------------------------

test_that("a stratified coxph has its Type III tests without the strata", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~
      age + factor(ph.ecog) + survival::strata(sex),
    data = survival::lung
  )
  x <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    partial_type = "III",
    output = "long"
  )
  # A term of one coefficient: its Wald chi-square is z^2.
  z <- summary(fit)$coefficients["age", "z"]
  chi_age <- x$estimate[x$term == "age" & x$estimate_type == "partial_chi2"]
  expect_equal(chi_age, z^2, tolerance = 1e-8)
  # The factor: one test of its three coefficients.
  chi_f <- unique(x$estimate[
    x$estimate_type == "partial_chi2" & grepl("ph.ecog", x$term, fixed = TRUE)
  ])
  b <- stats::coef(fit)[2:4]
  V <- stats::vcov(fit)[2:4, 2:4]
  expect_equal(chi_f, drop(t(b) %*% solve(V) %*% b), tolerance = 1e-6)
})

test_that("a coxph with tt() has no Type III test, and says so per term", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + tt(age),
    data = survival::lung,
    tt = function(x, t, ...) x * log(t + 20)
  )
  # tt() is a special of the formula: the sum-to-zero design is built
  # without it and no longer spans the fitted one.
  unbuilt <- spicy:::.type3_unbuilt
  expect_identical(
    .term_wald_test(fit, "age", stats::vcov(fit), "III"),
    unbuilt
  )
  expect_identical(
    .term_wald_test(fit, "tt(age)", stats::vcov(fit), "III"),
    unbuilt
  )
  res <- .cov015_warnings(table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    partial_type = "III",
    output = "long"
  ))
  expect_length(res$warnings, 2L)
  expect_match(res$warnings[[1L]], "partial chi-squared of `age`", fixed = TRUE)
  expect_match(res$warnings[[2L]], "of `tt(age)`", fixed = TRUE)
  # The reason is the design, not a singular variance.
  expect_match(res$warnings, "Type III design", fixed = TRUE, all = TRUE)
  expect_no_match(res$warnings, "singular", fixed = TRUE)
  expect_false("partial_chi2" %in% res$value$estimate_type)
  # Under Type II the same terms are tested.
  w2 <- .term_wald_test(fit, "age", stats::vcov(fit), "II")
  expect_equal(w2$df, 1)
  expect_gt(w2$chi2, 0)
})

test_that("a ridge() term of coxph leaves the Type III design unmatched", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ ridge(age, ph.ecog, theta = 1) + sex,
    data = survival::lung
  )
  # The coefficients "ridge(age)" are no column of the design.
  expect_identical(
    .term_wald_test(fit, "sex", stats::vcov(fit), "III"),
    spicy:::.type3_unbuilt
  )
  expect_equal(
    .term_wald_test(fit, "sex", stats::vcov(fit), "II")$chi2,
    unname(stats::coef(fit)["sex"]^2 / stats::vcov(fit)["sex", "sex"])
  )
})

test_that("a frailty() coxph names the Type III design as the reason", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex + frailty(inst),
    data = survival::lung
  )
  res <- .cov015_warnings(table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    partial_type = "III",
    output = "long"
  ))
  expect_length(res$warnings, 2L)
  expect_match(
    res$warnings,
    "is not computed: its Type III design (factors coded to sum to zero)",
    fixed = TRUE,
    all = TRUE
  )
  expect_no_match(res$warnings, "singular", fixed = TRUE)
})

test_that("an aliased term has no Type II Wald test", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  d <- mtcars
  d$wt2 <- d$wt * 2
  fit <- lm(mpg ~ wt + wt2 + hp, data = d)
  V <- sandwich::vcovHC(fit, type = "HC3")
  expect_null(.term_wald_test(fit, "wt2", V, "II"))
  expect_null(.term_wald_test(fit, "nonexistent", V, "II"))
  hp <- .term_wald_test(fit, "hp", V, "II")
  expect_equal(hp$chi2, unname(coef(fit)["hp"]^2 / V["hp", "hp"]))
})

# ---- glm under a robust variance -------------------------------------------

test_that("a singular robust variance leaves the partial chi-square empty", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  fit <- glm(am ~ factor(cyl) + wt, family = binomial, data = mtcars)
  # Two clusters: the CR0 matrix has rank 1 on the two coefficients of
  # the factor.
  w <- expect_warning(
    x <- table_regression(
      fit,
      vcov = "CR0",
      cluster = mtcars$vs,
      show_columns = c("b", "p", "partial_chi2"),
      output = "long"
    ),
    "The partial chi-squared of `factor(cyl)` in the model is not computed",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  chi <- x[x$estimate_type == "partial_chi2", ]
  expect_identical(chi$term, "wt")
})

test_that("a singular robust variance leaves the partial F empty", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  # A Gamma glm estimates its dispersion: its term test is an F.
  fit <- glm(mpg ~ factor(cyl) + wt, family = Gamma, data = mtcars)
  expect_warning(
    x <- table_regression(
      fit,
      vcov = "CR0",
      cluster = mtcars$vs,
      show_columns = c("b", "p", "partial_f"),
      output = "long"
    ),
    "The partial F of `factor(cyl)` in the model is not computed",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(x$term[x$estimate_type == "partial_f"], "wt")
})

# ---- the likelihood-ratio tests of coxph and polr ---------------------------

test_that("a coxph fitted without `data` is refitted on its own vectors", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lung <- survival::lung
  fit <- local({
    tt <- lung$time
    st <- lung$status
    a <- lung$age
    s <- lung$sex
    survival::coxph(survival::Surv(tt, st) ~ a + s)
  })
  x <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    output = "long"
  )
  # The likelihood ratio of `a`: the fit without it, on the same rows.
  keep <- stats::complete.cases(lung[c("time", "status", "age", "sex")])
  d <- lung[keep, ]
  red <- survival::coxph(survival::Surv(time, status) ~ sex, data = d)
  lr <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(red)))
  expect_equal(
    x$estimate[x$term == "a" & x$estimate_type == "partial_chi2"],
    lr,
    tolerance = 1e-6
  )
})

test_that("rows gone from the data of a coxph leave its tests empty", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung
  # The frame stored in the fit names the rows of the fit.
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = d,
    model = TRUE
  )
  d <- d[-(1:5), ]
  w <- expect_warning(
    x <- table_regression(
      fit,
      show_columns = c("b", "p", "partial_chi2"),
      output = "long"
    ),
    "the rows of the fit are no longer in its data",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_match(conditionMessage(w), "Refit the model", fixed = TRUE)
  expect_false("partial_chi2" %in% x$estimate_type)
})

test_that("a refit that fails names its error", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- survival::lung
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = d,
    model = TRUE
  )
  # The stored frame gives the rows; the refit no longer finds `age`.
  d$age <- NULL
  expect_warning(
    x <- table_regression(
      fit,
      show_columns = c("b", "p", "partial_chi2"),
      output = "long"
    ),
    "the refit of the model failed (",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_false("partial_chi2" %in% x$estimate_type)
})

test_that("factor metadata that cannot be read leaves the test rows by term", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
  ref <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    output = "long"
  )
  # The reading of the term tests fails; the frame's own succeeds.
  real <- detect_factor_term_meta
  local_mocked_bindings(detect_factor_term_meta = function(fit) {
    from_tests <- vapply(
      sys.calls(),
      function(cl) identical(cl[[1L]], quote(.attach_partial_chi2_ml)),
      logical(1)
    )
    if (any(from_tests)) {
      stop("no metadata")
    }
    real(fit)
  })
  x <- table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    output = "long"
  )
  sel <- function(z) z[z$estimate_type == "partial_chi2", c("term", "estimate")]
  expect_identical(sel(x)$term, c("age", "sex"))
  expect_equal(sel(x)$estimate, sel(ref)$estimate)
})

test_that("the failed refit of the relatives of a term is its reason", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- MASS::polr(
    Sat ~ Infl * Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  trm <- stats::terms(fit)
  asgn <- .coef_term_assign(fit)
  ref <- .ml_refit_without(fit, character(0), reference = TRUE)
  real <- .ml_refit_without
  local_mocked_bindings(
    .ml_refit_without = function(fit, drop, ...) {
      if (identical(drop, "Infl:Cont")) {
        return(list(reason = "the relatives failed"))
      }
      real(fit, drop, ...)
    }
  )
  # The term `Infl`: the base refit drops it and its interaction, the
  # larger one the interaction alone, which fails.
  expect_identical(
    .ml_type2_lrt(fit, trm, asgn, "Infl", ref),
    list(reason = "the relatives failed")
  )
})

test_that("polr: no convergence is a warning of the refit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- suppressWarnings(MASS::polr(
    Sat ~ Infl + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE,
    control = list(maxit = 3)
  ))
  expect_gt(fit$convergence, 0L)
  ref <- .ml_refit_without(fit, character(0), reference = TRUE)
  expect_identical(ref$warnings, "no convergence")
})

test_that("a reduced refit that warns anew leaves its term empty", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  fit <- MASS::polr(
    Sat ~ Infl + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  # The reduced refits stop after one iteration: a warning the full model
  # does not give.
  local_mocked_bindings(
    .ml_restrict_start = function(cl, fit, drop, env) {
      cl$control <- list(maxit = 1L)
      cl
    }
  )
  res <- .cov015_warnings(table_regression(
    fit,
    show_columns = c("b", "p", "partial_chi2"),
    output = "long"
  ))
  expect_length(res$warnings, 2L)
  expect_true(all(grepl(
    "the refit without it failed (no convergence)",
    res$warnings,
    fixed = TRUE
  )))
  expect_false("partial_chi2" %in% res$value$estimate_type)
})

# ---- R/regression_nested.R ---------------------------------------------------

test_that("the change of AIC and BIC of mixed models falls back on the fits", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m0 <- lme4::lmer(
    Reaction ~ 1 + (1 | Subject),
    data = lme4::sleepstudy,
    REML = FALSE
  )
  m1 <- lme4::lmer(
    Reaction ~ Days + (1 | Subject),
    data = lme4::sleepstudy,
    REML = FALSE
  )
  # An engine whose anova() table has no AIC or BIC column.
  real <- stats::anova
  local_mocked_bindings(
    anova = function(object, ...) {
      av <- real(object, ...)
      av[setdiff(names(av), c("AIC", "BIC"))]
    },
    .package = "stats"
  )
  res <- compute_one_pair_mixed(m0, m1)
  expect_equal(res$aic_change, stats::AIC(m1) - stats::AIC(m0))
  expect_equal(res$bic_change, stats::BIC(m1) - stats::BIC(m0))
  expect_equal(
    res$lrt_change,
    2 * (as.numeric(stats::logLik(m1)) - as.numeric(stats::logLik(m0)))
  )
})

test_that("fixest: a pair given the wrong way round has no test", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  f0 <- fixest::feols(mpg ~ wt | cyl, data = mtcars)
  f1 <- fixest::feols(mpg ~ wt + hp | cyl, data = mtcars)
  na <- list(stat = NA_real_, p = NA_real_, df = NA_real_)
  expect_identical(fixest_twin_lrt(f1, f0), na)
  ok <- fixest_twin_lrt(f0, f1)
  expect_identical(ok$df, 1)
})

test_that("the nested F test needs a smaller model with fewer parameters", {
  skip_on_cran()
  g0 <- glm(mpg ~ wt, data = mtcars)
  g1 <- glm(mpg ~ wt + hp, data = mtcars)
  na <- list(f = NA_real_, p = NA_real_, df1 = NA_real_, df2 = NA_real_)
  expect_identical(dispersion_f_test(NA_real_, g0, g1), na)
  expect_identical(dispersion_f_test(5, g1, g0), na)
  ok <- dispersion_f_test(5, g0, g1)
  expect_equal(ok$df1, 1)
  expect_equal(ok$df2, stats::df.residual(g1))
})

test_that("a fixest fit without a log-likelihood has no AIC", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  f1 <- fixest::feols(mpg ~ wt + hp | cyl, data = mtcars)
  expect_true(is.finite(ic_or_na(stats::AIC, f1)))
  local_mocked_bindings(.fixest_twin_loglik = function(fit) stop("none"))
  expect_identical(ic_or_na(stats::AIC, f1), NA_real_)
  expect_identical(ic_or_na(stats::BIC, f1), NA_real_)
})
