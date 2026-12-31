# Opt-in per-term significance tests for random-effect variance components
# (re_test = "lrt" / "rlrt"). Never Wald (boundary); the LRT uses the
# chi-bar-squared mixture, the RLRT the exact simulated null. Cross-validated
# to lmerTest::ranova (statistic/df) and RLRsim::exactRLRT (statistic + p).
# Design: dev/mixed_random_effects_rows_spec.md.

.rt_lmer_slope <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (Days | Subject), data = lme4::sleepstudy)
}
.rt_lmer_int <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}
.rt_vc <- function(fit, ...) {
  skip_if_not_installed("broom")
  td <- broom::tidy(table_regression(fit, ...))
  td[td$estimate_type == "vc", , drop = FALSE]
}

test_that("lrt: slope test matches lmerTest::ranova statistic and df", {
  skip_if_not_installed("lmerTest")
  fit <- .rt_lmer_slope()
  vc <- .rt_vc(fit, re_test = "lrt")
  tested <- vc[!is.na(vc$p.value), ]
  # only the slope is tested (ranova scheme): 1 row, the Days SD row
  expect_equal(nrow(tested), 1L)
  expect_match(tested$term, "re::Subject::Days", fixed = TRUE)
  expect_identical(tested$test_type, "chibar2")

  rn <- as.data.frame(lmerTest::ranova(lmerTest::as_lmerModLmerTest(fit)))
  expect_equal(tested$statistic, rn$LRT[2L], tolerance = 1e-6)
  expect_equal(tested$df, rn$Df[2L])
  # chi-bar-squared mixture p is smaller than ranova's plain (conservative)
  # chi-square p, and at least half of it
  expect_lt(tested$p.value, rn[["Pr(>Chisq)"]][2L])
  expect_gte(tested$p.value, rn[["Pr(>Chisq)"]][2L] / 2)
})

test_that("lrt: intercept-only model reuses the whole-block null LRT", {
  fit <- .rt_lmer_int()
  vc <- .rt_vc(fit, re_test = "lrt")
  tested <- vc[!is.na(vc$p.value), ]
  expect_equal(nrow(tested), 1L)
  nl <- spicy:::.compute_null_model_lrt(fit)
  expect_equal(tested$statistic, nl$chi2, tolerance = 1e-8)
  expect_equal(tested$p.value, nl$p_chibar2, tolerance = 1e-12)
})

test_that("lrt: the only term of a bar without intercept drops the bar", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- lme4::sleepstudy
  # The bar alone: the test is the whole-block LR, as for (1 | g). By hand,
  # REML against the REML log-likelihood of the linear model, and the p of
  # the boundary, 0.5 * chi2_1.
  skip_if_not_installed("nlme")
  fit <- lme4::lmer(Reaction ~ Days + (0 + Days | Subject), ss)
  expect_no_warning(res <- spicy:::.compute_re_term_tests(fit, "lrt"))
  chi2 <- 2 *
    (as.numeric(stats::logLik(fit)) -
      as.numeric(stats::logLik(
        nlme::gls(Reaction ~ Days, data = ss, method = "REML")
      )))
  expect_equal(res$term, "Days")
  expect_equal(res$statistic, chi2, tolerance = 1e-6)
  expect_equal(
    res$p_value,
    0.5 * stats::pchisq(chi2, 1, lower.tail = FALSE),
    tolerance = 1e-6
  )
  # Beside another bar: the bar is dropped, as by hand.
  fit2 <- lme4::lmer(Reaction ~ Days + (1 | Subject) + (0 + Days | Subject), ss)
  red <- lme4::lmer(Reaction ~ Days + (1 | Subject), ss)
  res2 <- spicy:::.compute_re_term_tests(fit2, "lrt")
  chi2 <- 2 * (as.numeric(stats::logLik(fit2)) - as.numeric(stats::logLik(red)))
  expect_equal(res2$statistic[res2$term == "Days"], chi2, tolerance = 1e-6)
  # A glmer, ML against the glm.
  cb <- lme4::cbpp
  cb$x <- as.numeric(cb$period)
  fit3 <- lme4::glmer(
    cbind(incidence, size - incidence) ~ x + (0 + x | herd),
    family = binomial,
    data = cb
  )
  expect_no_warning(res3 <- spicy:::.compute_re_term_tests(fit3, "lrt"))
  g <- stats::glm(cbind(incidence, size - incidence) ~ x, binomial, cb)
  chi2 <- 2 * (as.numeric(stats::logLik(fit3)) - as.numeric(stats::logLik(g)))
  expect_equal(res3$statistic, chi2, tolerance = 1e-6)
  expect_equal(
    res3$p_value,
    0.5 * stats::pchisq(chi2, 1, lower.tail = FALSE),
    tolerance = 1e-6
  )
})

test_that("rlrt matches RLRsim::exactRLRT on a single-component fit", {
  skip_if_not_installed("RLRsim")
  fit <- .rt_lmer_int()
  set.seed(42)
  vc <- .rt_vc(fit, re_test = "rlrt")
  tested <- vc[!is.na(vc$p.value), ]
  expect_equal(nrow(tested), 1L)
  expect_identical(tested$test_type, "rlrt")
  set.seed(42)
  orc <- RLRsim::exactRLRT(fit)
  expect_equal(tested$statistic, unname(orc$statistic), tolerance = 1e-8)
  expect_equal(tested$p.value, unname(orc$p.value), tolerance = 1e-3)
})

test_that("rlrt refuses richer random structures with a pointer to lrt", {
  skip_if_not_installed("RLRsim")
  fit <- .rt_lmer_slope()
  expect_error(
    table_regression(fit, re_test = "rlrt"),
    class = "spicy_unsupported"
  )
})

test_that("re_test validation and guards", {
  fit <- .rt_lmer_int()
  expect_error(
    table_regression(fit, re_test = "wald"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, re_test = "lrt", show_re = FALSE),
    class = "spicy_invalid_input"
  )
})

test_that("lrt works for nlme::lme (random = ~ slope | group)", {
  skip_if_not_installed("nlme")
  ml <- nlme::lme(
    distance ~ age + Sex,
    data = nlme::Orthodont,
    random = ~ age | Subject
  )
  vc <- .rt_vc(ml, re_test = "lrt")
  tested <- vc[!is.na(vc$p.value), ]
  expect_equal(nrow(tested), 1L)
  expect_match(tested$term, "re::Subject::age", fixed = TRUE)
  # oracle: hand REML LRT vs the intercept-only reduced refit (built
  # directly -- update(lme_fit) needs nlme on the search path)
  ml_red <- nlme::lme(
    distance ~ age + Sex,
    data = nlme::Orthodont,
    random = ~ 1 | Subject
  )
  chi2_h <- 2 *
    (as.numeric(stats::logLik(ml)) -
      as.numeric(stats::logLik(ml_red)))
  expect_equal(tested$statistic, chi2_h, tolerance = 1e-6)
})

test_that("lrt on an lme with no random intercept keeps it out of the refit", {
  skip_if_not_installed("nlme")
  set.seed(5)
  d <- data.frame(g = factor(rep(1:20, each = 8)), x = rnorm(160))
  d$z <- rnorm(160)
  u <- rnorm(20, 0, 0.8)
  v <- rnorm(20, 0, 0.6)
  d$y <- 1 + (0.5 + u[d$g]) * d$x + (0.3 + v[d$g]) * d$z + rnorm(160)
  # do.call() puts the data in the stored call, which the refits
  # through update() evaluate away from this block.
  ml <- do.call(
    nlme::lme,
    list(
      y ~ x + z,
      data = d,
      random = ~ 0 + x + z | g,
      control = nlme::lmeControl(opt = "optim")
    )
  )
  vc <- .rt_vc(ml, re_test = "lrt")
  tested <- vc[!is.na(vc$p.value) & grepl("::x$", vc$term), ]
  expect_equal(nrow(tested), 1L)
  # oracle: the REML refit without the x slope and without an intercept
  ml_red <- nlme::lme(
    y ~ x + z,
    data = d,
    random = ~ 0 + z | g,
    control = nlme::lmeControl(opt = "optim")
  )
  chi2_h <- 2 *
    (as.numeric(stats::logLik(ml)) - as.numeric(stats::logLik(ml_red)))
  expect_equal(tested$statistic, chi2_h, tolerance = 1e-6)
})

test_that("rlrt works for a single-component nlme::lme (matches exactRLRT)", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("RLRsim")
  mi <- nlme::lme(
    distance ~ age,
    data = nlme::Orthodont,
    random = ~ 1 | Subject
  )
  set.seed(7)
  vc <- .rt_vc(mi, re_test = "rlrt")
  tested <- vc[!is.na(vc$p.value), ]
  expect_equal(nrow(tested), 1L)
  set.seed(7)
  orc <- RLRsim::exactRLRT(mi)
  expect_equal(tested$statistic, unname(orc$statistic), tolerance = 1e-8)
})

test_that("lrt works for glmmTMB and never tests rho / residual", {
  skip_if_not_installed("glmmTMB")
  fit <- glmmTMB::glmmTMB(
    Reaction ~ Days + (Days | Subject),
    data = lme4::sleepstudy
  )
  vc <- .rt_vc(fit, re_test = "lrt")
  expect_true(any(!is.na(vc$p.value)))
  expect_true(all(is.na(vc$p.value[grepl("::cor", vc$term)])))
  expect_true(all(is.na(vc$p.value[grepl("Residual", vc$term)])))
})

test_that("lrt: the only conditional term, beside one of the zero part", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  # The term alone is dropped, and the random effects of the zero part stay:
  # the test of the note, of both, is another one.
  d <- glmmTMB::Salamanders
  tmb <- function(f, zi = ~ mined + (1 | site)) {
    glmmTMB::glmmTMB(f, ziformula = zi, family = stats::poisson, data = d)
  }
  fit <- tmb(count ~ mined + (1 | site))
  res <- .compute_re_term_tests(fit, "lrt", components = FALSE)
  want <- 2 * as.numeric(stats::logLik(fit) - stats::logLik(tmb(count ~ mined)))
  expect_equal(res$statistic, want, tolerance = 1e-6)
  expect_equal(res$df, 1)
  both <- .compute_null_model_lrt(fit)
  expect_identical(both$df, 2L)
  expect_gt(both$chi2, want + 1)
  # `~ .` stands for the formula of the model, not for that of the reduced one.
  dot <- tmb(count ~ mined + (1 | site), ~.)
  expect_equal(
    .compute_re_term_tests(dot, "lrt", components = FALSE),
    res,
    tolerance = 1e-6
  )
})

test_that("lrt: an `offset =` argument counts once in the reduced model", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Salamanders
  argument <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site) + (1 | spp),
    d,
    stats::poisson,
    offset = cover
  )
  term <- glmmTMB::glmmTMB(
    count ~ mined + offset(cover) + (1 | site) + (1 | spp),
    d,
    stats::poisson
  )
  want <- .compute_re_term_tests(term, "lrt")
  expect_gt(min(want$statistic), 5)
  expect_equal(.compute_re_term_tests(argument, "lrt"), want, tolerance = 1e-6)
})

test_that("lrt: each term of a double bar is dropped alone", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  # glmmTMB fits `(Days || Subject)` as one term, and each of its two standard
  # deviations keeps its own test.
  tmb <- function(f) glmmTMB::glmmTMB(f, data = lme4::sleepstudy)
  ll <- function(f) as.numeric(stats::logLik(tmb(f)))
  fit <- tmb(Reaction ~ Days + (Days || Subject))
  res <- .compute_re_term_tests(fit, "lrt")
  own <- 2 *
    (as.numeric(stats::logLik(fit)) -
      c(
        ll(Reaction ~ Days + (0 + Days | Subject)),
        ll(Reaction ~ Days + (1 | Subject))
      ))
  expect_identical(res$term, c("(Intercept)", "Days"))
  expect_equal(res$statistic, own, tolerance = 1e-5)
  expect_equal(res$df, c(1, 1))
  expect_gt(.compute_null_model_lrt(fit)$chi2, max(own) + 1)
})

test_that("lrt: each term of a nested group has its test", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("glmmTMB")
  f <- strength ~ 1 + (1 | batch / cask)
  fit <- lmerTest::lmer(f, lme4::Pastes, REML = FALSE)
  res <- .compute_re_term_tests(fit, "lrt")
  want <- as.data.frame(lmerTest::ranova(fit))
  expect_identical(res$group, c("cask:batch", "batch"))
  expect_gt(res$statistic[[1L]], 5)
  expect_equal(res$statistic, want$LRT[-1L], tolerance = 1e-5)
  tmb <- .compute_re_term_tests(glmmTMB::glmmTMB(f, lme4::Pastes), "lrt")
  own <- c("group", "statistic", "df")
  expect_equal(tmb[own], res[own], tolerance = 1e-4)
})

# Random slopes of a numeric variable, of a factor of three levels (`f`) and
# of one of two (`h`).
.rt_slopes <- function() {
  set.seed(44)
  d <- data.frame(g = factor(rep(1:60, each = 18)))
  d$f <- factor(sample(c("a", "b", "c"), 1080, TRUE))
  d$h <- factor(sample(c("no", "yes"), 1080, TRUE))
  d$x <- rnorm(1080)
  u <- lapply(c(0.7, 0.25, 0.6, 0.5, 0.4), function(s) rnorm(60, sd = s))
  u <- do.call(cbind, u)[d$g, ]
  own <- cbind(1, d$x, d$f == "b", d$f == "c", d$h == "yes")
  d$y <- 1 + 0.3 * d$x + rowSums(u * own) + rnorm(1080)
  d
}
# Four random effects of one group: the default optimizer of lmer() stops
# before the maximum.
.rt_lmer <- function(formula, d) {
  lme4::lmer(
    formula,
    d,
    control = lme4::lmerControl(
      optimizer = "bobyqa",
      calc.derivs = FALSE,
      check.conv.singular = "ignore"
    )
  )
}

# The test of a refit by hand: the statistic, its df and its p.
.rt_by_hand <- function(fit, red) {
  full <- stats::logLik(fit)
  red <- stats::logLik(red)
  chi2 <- 2 * (as.numeric(full) - as.numeric(red))
  q <- attr(full, "df") - attr(red, "df")
  c(chi2, q, mean(stats::pchisq(chi2, c(q - 1, q), lower.tail = FALSE)))
}
.rt_values <- function(tests, term) {
  unlist(
    tests[tests$term == term, c("statistic", "df", "p_value")],
    FALSE,
    FALSE
  )
}

test_that("lrt: the df of a slope counts each covariance of its bar", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  skip_if_not_installed("nlme")
  d <- .rt_slopes()
  # The slope of `x` has a covariance with the intercept and with each of the
  # two contrasts of `f`. Those have two standard deviations and no test.
  fit <- .rt_lmer(y ~ x + f + (x + f | g), d)
  expect_warning(
    res <- .compute_re_term_tests(fit, "lrt"),
    "the random term `f` (g) is not tested",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(res$term, "x")
  hand <- .rt_by_hand(fit, .rt_lmer(y ~ x + f + (f | g), d))
  expect_identical(hand[[2L]], 4)
  expect_equal(.rt_values(res, "x"), hand, tolerance = 1e-5)
  ranova <- as.data.frame(lmerTest::ranova(lmerTest::as_lmerModLmerTest(fit)))
  ranova <- ranova["x in (x + f | g)", c("LRT", "Df")]
  expect_equal(unlist(ranova, FALSE, FALSE), hand[1:2], tolerance = 1e-5)

  lme <- function(random) {
    nlme::lme(
      y ~ x + f,
      d,
      random = random,
      control = nlme::lmeControl(opt = "optim", maxIter = 200, msMaxIter = 200)
    )
  }
  fit <- lme(~ x + f | g)
  expect_warning(
    res <- .compute_re_term_tests(fit, "lrt"),
    "the random term `f` (g) is not tested",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  # Another optimizer.
  expect_equal(.rt_values(res, "x")[1:2], hand[1:2], tolerance = 1e-3)
})

test_that("lrt: the slope of a factor of two levels has its test", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("broom")
  # Its one standard deviation is named after the level.
  d <- .rt_slopes()
  fit <- .rt_lmer(y ~ h + (h | g), d)
  rows <- .rt_vc(fit, re_test = "lrt")
  hand <- .rt_by_hand(fit, .rt_lmer(y ~ h + (1 | g), d))
  own <- rows[rows$term == "re::g::hyes", c("statistic", "df", "p.value")]
  expect_equal(unlist(own, FALSE, FALSE), hand, tolerance = 1e-5)
})

test_that("lrt: a term that adds nothing has a p-value of 1", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # `(f || g)` of lme4 is (1 | g) + (0 + f | g), whose second bar has the
  # intercept of the first: the two log-likelihoods are equal but for their
  # rounding.
  d <- .rt_slopes()
  fit <- .rt_lmer(y ~ x + f + (f || g), d)
  expect_warning(
    res <- .compute_re_term_tests(fit, "lrt"),
    "the random term `f` (g) is not tested",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_identical(.rt_values(res, "(Intercept)"), c(0, 1, 1))
})

test_that("lrt: the slope beside a factor in a double bar has its test", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .rt_slopes()
  # In glmmTMB, the effects of `(x + f || g)` are independent, and the model
  # without `x` is that of `(f || g)`. `f` has a standard deviation for each
  # of its contrasts, and one for each of its levels without the intercept.
  tmb <- function(f) glmmTMB::glmmTMB(f, d)
  fit <- tmb(y ~ x + f + (x + f || g))
  said <- capture_warnings(res <- .compute_re_term_tests(fit, "lrt"))
  expect_identical(res$term, "x")
  want <- .rt_by_hand(fit, tmb(y ~ x + f + (f || g)))
  expect_gt(want[[1L]], 5)
  expect_equal(.rt_values(res, "x"), want, tolerance = 1e-5)
  expect_length(said, 2L)
  expect_match(said[[1L]], "`(Intercept)` (g) is not tested", fixed = TRUE)
  expect_match(said[[1L]], "a standard deviation for `fa` too", fixed = TRUE)
  expect_match(said[[2L]], "`f` (g) is not tested", fixed = TRUE)
  expect_match(
    said[[2L]],
    "2 standard deviations, and a row of the table tests one standard deviation.",
    fixed = TRUE
  )
})

test_that("lrt: an effect that another term has too is not tested", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # Without `(1 | Subject)`, the bar beside it keeps the intercepts.
  d <- lme4::sleepstudy
  fit <- .rt_lmer(Reaction ~ Days + (1 | Subject) + (Days | Subject), d)
  said <- capture_warnings(res <- .compute_re_term_tests(fit, "lrt"))
  expect_length(said, 1L)
  expect_match(said, "`(Intercept)` (Subject) is not tested", fixed = TRUE)
  expect_match(
    said,
    "Another random term of the model has the same effects.",
    fixed = TRUE
  )
  expect_identical(res$term, "Days")
})

test_that("lrt: a fit without a log-likelihood has no test", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .rt_slopes()
  fit <- glmmTMB::glmmTMB(y ~ x + (x | g), d)
  # logLik() gives none to a fit whose Hessian is not positive definite.
  fit$sdr$pdHess <- FALSE
  expect_identical(as.numeric(logLik(fit)), NA_real_)
  expect_warning(
    expect_null(.compute_re_term_tests(fit, "lrt")),
    "Per-term LR tests are not computed: the model has no log-likelihood.",
    fixed = TRUE,
    class = "spicy_fallback"
  )
})

test_that("lrt: a model without the term that has no log-likelihood is said", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- .rt_slopes()
  fit <- glmmTMB::glmmTMB(y ~ x + (x | g), d)
  real <- glmmTMB::glmmTMB
  local_mocked_bindings(
    glmmTMB = function(...) {
      red <- real(...)
      red$sdr$pdHess <- FALSE
      red
    },
    .package = "glmmTMB"
  )
  expect_warning(
    expect_null(.compute_re_term_tests(fit, "lrt")),
    "the reduced refit for random term `x` (g) failed",
    fixed = TRUE,
    class = "spicy_fallback"
  )
})

test_that("lrt: a slope that an interaction contains is not tested", {
  skip_on_cran()
  skip_if_not_installed("lmerTest")
  # The scheme of ranova(). Without the slope of `x`, `x:h` would have one for
  # each level of `h`: the same model.
  d <- .rt_slopes()
  fit <- .rt_lmer(y ~ x * h + (x * h | g), d)
  expect_no_warning(res <- .compute_re_term_tests(fit, "lrt"))
  ranova <- as.data.frame(lmerTest::ranova(lmerTest::as_lmerModLmerTest(fit)))
  expect_identical(rownames(ranova)[-1L], "x:h in (x * h | g)")
  expect_identical(res$term, "x:hyes")
  expect_equal(res$statistic, ranova$LRT[[2L]], tolerance = 1e-5)
  expect_equal(res$df, ranova$Df[[2L]])
})

test_that("lrt refits a model whose data exists only inside a function", {
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # The reduced refits used to re-evaluate the call from spicy's frame,
  # where `dd` is not visible: the rows stayed NA with a warning (lme and
  # glmmTMB; lme4's update() already looked where the formula was made).
  # Oracle: the same model fitted on data visible everywhere.
  d <- as.data.frame(nlme::Orthodont)
  d$Subject <- factor(d$Subject, ordered = FALSE)
  assign(".rt_d", d, envir = globalenv())
  withr::defer(rm(".rt_d", envir = globalenv()))
  .rt_d <- d
  tested <- function(fit) {
    vc <- expect_no_warning(.rt_vc(fit, re_test = "lrt"))
    vc[!is.na(vc$p.value), c("term", "statistic", "p.value")]
  }
  fitters <- list(
    lme = function(dd) {
      rf <- ~ age | Subject
      nlme::lme(distance ~ age + Sex, random = rf, data = dd)
    },
    # Without its data, getData() of the fit evaluates `dd` where it
    # cannot be found.
    lme_nokeep = function(dd) {
      nlme::lme(
        distance ~ age + Sex,
        random = ~ age | Subject,
        data = dd,
        keep.data = FALSE
      )
    },
    lme_subset = function(dd) {
      nlme::lme(
        distance ~ age,
        random = ~ age | Subject,
        data = dd,
        subset = Sex == "Male"
      )
    },
    lmer = function(dd) {
      lme4::lmer(distance ~ age + Sex + (age | Subject), data = dd)
    },
    glmmTMB = function(dd) {
      glmmTMB::glmmTMB(
        distance ~ age + Sex + (age | Subject),
        data = dd,
        REML = TRUE
      )
    }
  )
  global <- list(
    lme = nlme::lme(
      distance ~ age + Sex,
      random = ~ age | Subject,
      data = .rt_d
    ),
    lme_nokeep = nlme::lme(
      distance ~ age + Sex,
      random = ~ age | Subject,
      data = .rt_d
    ),
    lme_subset = nlme::lme(
      distance ~ age,
      random = ~ age | Subject,
      data = .rt_d,
      subset = Sex == "Male"
    ),
    lmer = lme4::lmer(distance ~ age + Sex + (age | Subject), data = .rt_d),
    glmmTMB = glmmTMB::glmmTMB(
      distance ~ age + Sex + (age | Subject),
      data = .rt_d,
      REML = TRUE
    )
  )
  for (cls in names(fitters)) {
    oracle <- tested(global[[cls]])
    expect_equal(nrow(oracle), 1L, info = cls)
    expect_equal(tested(fitters[[cls]](d)), oracle, info = cls)
    # The same through lapply(), a common way to fit by subgroup.
    expect_equal(tested(lapply(list(d), fitters[[cls]])[[1L]]), oracle)
  }
})

test_that("the data of an lme is NULL where they are gone or changed", {
  skip_if_not_installed("nlme")
  d <- as.data.frame(nlme::Orthodont)
  # No `data` argument: the variables are those of the calling frame.
  distance <- d$distance
  age <- d$age
  Subject <- factor(d$Subject, ordered = FALSE)
  no_arg <- nlme::lme(distance ~ age, random = ~ 1 | Subject, keep.data = FALSE)
  expect_equal(
    .nlme_get_data(no_arg),
    data.frame(distance = distance, age = age, Subject = Subject)
  )
  age <- age + 1
  expect_null(.nlme_get_data(no_arg))
  # A `data` that no longer exists where the formula was made.
  gone <- local({
    dd <- d
    fit <- nlme::lme(
      distance ~ age,
      random = ~ 1 | Subject,
      data = dd,
      keep.data = FALSE
    )
    rm(dd)
    fit
  })
  expect_null(.nlme_get_data(gone))
})

test_that("the footer discloses the per-term test", {
  fit <- .rt_lmer_slope()
  out <- paste(
    capture.output(print(table_regression(fit, re_test = "lrt"))),
    collapse = "\n"
  )
  expect_match(out, "chi-bar-squared reference", fixed = TRUE)
})

test_that("stars never land on variance-component rows", {
  fit <- .rt_lmer_slope()
  df <- table_regression(fit, re_test = "lrt", stars = TRUE)
  b_col <- names(df)[2]
  re_rows <- grepl("Subject", df$Variable, fixed = TRUE)
  expect_false(any(grepl("[*]", df[[b_col]][re_rows])))
  # while the fixed-effect rows do get stars
  expect_true(any(grepl("[*]", df[[b_col]][df$Variable == "Days"])))
})

# Phase 3 matrix – rd-core:re-test-never-corr-residual
test_that("the whole-block footer LR test is unaffected by re_test", {
  fit <- .rt_lmer_int()
  note_none <- attr(table_regression(fit, re_test = "none"), "note")
  note_lrt <- attr(table_regression(fit, re_test = "lrt"), "note")
  # The block-level sentence of the note, one paragraph.
  block_line <- function(note) {
    regmatches(
      note,
      regexpr(
        "Random effects \\([^)]*\\): LR test vs linear regression[^\n]*?[.](?= \\p{Lu}|$|\n)",
        note,
        perl = TRUE
      )
    )
  }
  # The block-level chi-bar-squared footer sentence exists in both modes
  # and is byte-identical: re_test only adds per-term p-values.
  l_none <- block_line(note_none)
  l_lrt <- block_line(note_lrt)
  expect_length(l_none, 1L)
  expect_identical(l_lrt, l_none)
  # The per-term disclosure line is the only addition under 'lrt'.
  expect_match(note_lrt, "Random-effect p-values", fixed = TRUE)
  expect_no_match(note_none, "Random-effect p-values", fixed = TRUE)
})

test_that("rlrt on an lme ignores the missing values of a column the model does not use", {
  skip_if_not_installed("RLRsim")
  skip_if_not_installed("nlme")
  set.seed(11)
  d <- data.frame(g = factor(rep(1:12, each = 8)), x = rnorm(96))
  d$y <- d$x + rep(rnorm(12), each = 8) + rnorm(96)
  d$unused <- ifelse(d$x > 0, NA, 1)
  fit <- nlme::lme(y ~ x, random = ~ 1 | g, data = d)
  ref <- RLRsim::exactRLRT(nlme::lme(
    y ~ x,
    random = ~ 1 | g,
    data = d[c("y", "x", "g")]
  ))
  expect_no_warning(res <- .compute_re_term_tests(fit, "rlrt"))
  expect_equal(res$statistic, unname(ref$statistic))
})
