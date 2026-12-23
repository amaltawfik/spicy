# ---------------------------------------------------------------------------
# Phase 7c9a tests: Nakagawa & Schielzeth (2013) marginal / conditional R^2
# for mixed-effects fits. Covers schema population, performance oracle,
# Gaussian closed-form cross-validation, default token injection, and
# end-to-end rendering.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_lmer_ns <- function() {
  skip_if_not_installed("lme4")
  lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_glmer_ns <- function() {
  skip_if_not_installed("lme4")
  suppressMessages(suppressWarnings(
    lme4::glmer(
      cbind(incidence, size - incidence) ~ period + (1 | herd),
      data = lme4::cbpp,
      family = binomial
    )
  ))
}

# The cbpp model on its expanded 0/1 rows: one row a trial.
.fit_glmer_ns_expanded <- function() {
  skip_if_not_installed("lme4")
  d <- lme4::cbpp
  long <- d[rep(seq_len(nrow(d)), d$size), c("herd", "period")]
  long$y <- unlist(lapply(seq_len(nrow(d)), function(i) {
    rep(c(1, 0), c(d$incidence[i], d$size[i] - d$incidence[i]))
  }))
  suppressMessages(suppressWarnings(
    lme4::glmer(y ~ period + (1 | herd), data = long, family = binomial)
  ))
}

.fit_glmmTMB_ns <- function() {
  skip_if_not_installed("glmmTMB")
  glmmTMB::glmmTMB(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
}

.fit_lme_ns <- function() {
  skip_if_not_installed("nlme")
  nlme::lme(distance ~ age, data = nlme::Orthodont, random = ~ 1 | Subject)
}


# ---- 1. Schema: fit_stats carries r2_marginal + r2_conditional ----------

test_that("lmer fit_stats has r2_marginal and r2_conditional fields", {
  skip_if_not_installed("performance")
  fit <- .fit_lmer_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  expect_true("r2_marginal" %in% names(fs))
  expect_true("r2_conditional" %in% names(fs))
  expect_true(is.finite(fs$r2_marginal))
  expect_true(is.finite(fs$r2_conditional))
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(fs$r2_marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-8)
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-8
  )
})

test_that("glmer fit_stats has r2_marginal and r2_conditional fields", {
  skip_if_not_installed("performance")
  fit <- .fit_glmer_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  expect_true("r2_marginal" %in% names(fs))
  expect_true("r2_conditional" %in% names(fs))
  expect_true(is.finite(fs$r2_marginal))
  expect_true(is.finite(fs$r2_conditional))
  # A cbind() binomial gets the R^2 of its expanded 0/1 rows, as
  # performance computes it on them (two fits of one model).
  oracle <- performance::r2_nakagawa(.fit_glmer_ns_expanded(), verbose = FALSE)
  expect_equal(fs$r2_marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-5)
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-5
  )
})

test_that("glmmTMB fit_stats has r2_marginal and r2_conditional fields", {
  skip_if_not_installed("performance")
  fit <- .fit_glmmTMB_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  expect_true("r2_marginal" %in% names(fs))
  expect_true("r2_conditional" %in% names(fs))
  expect_true(is.finite(fs$r2_marginal))
  expect_true(is.finite(fs$r2_conditional))
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(fs$r2_marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-8)
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-8
  )
})

test_that("lme fit_stats has r2_marginal and r2_conditional fields", {
  skip_if_not_installed("performance")
  fit <- .fit_lme_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  expect_true("r2_marginal" %in% names(fs))
  expect_true("r2_conditional" %in% names(fs))
  expect_true(is.finite(fs$r2_marginal))
  expect_true(is.finite(fs$r2_conditional))
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(fs$r2_marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-8)
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-8
  )
})


# ---- 2. Oracle: matches performance::r2_nakagawa() directly --------------

test_that("lmer R^2 matches performance::r2_nakagawa() to 1e-10", {
  skip_if_not_installed("performance")
  fit <- .fit_lmer_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(
    fs$r2_marginal,
    as.numeric(oracle$R2_marginal),
    tolerance = 1e-10
  )
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-10
  )
})

test_that("glmmTMB R^2 matches performance::r2_nakagawa() to 1e-10", {
  skip_if_not_installed("performance")
  fit <- .fit_glmmTMB_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(
    fs$r2_marginal,
    as.numeric(oracle$R2_marginal),
    tolerance = 1e-10
  )
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-10
  )
})

test_that("lme R^2 matches performance::r2_nakagawa() to 1e-10", {
  skip_if_not_installed("performance")
  fit <- .fit_lme_ns()
  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(
    fs$r2_marginal,
    as.numeric(oracle$R2_marginal),
    tolerance = 1e-10
  )
  expect_equal(
    fs$r2_conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-10
  )
})


# ---- 3. Closed-form: Gaussian sleepstudy intercept-only model -----------

test_that("Gaussian lmer R^2 matches manual variance-decomposition formula", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  fit <- .fit_lmer_ns()
  # Manual Nakagawa formula for Gaussian: see Nakagawa & Schielzeth
  # (2013) Eq. 26 + 29. var_f = var(X * beta_fixed); var_g = sum of
  # group variances; var_e = sigma^2.
  X <- lme4::getME(fit, "X")
  betaf <- lme4::fixef(fit)
  var_f <- as.numeric(stats::var(as.vector(X %*% betaf)))
  vc <- as.data.frame(lme4::VarCorr(fit))
  var_g <- sum(vc$vcov[vc$grp != "Residual"])
  var_e <- vc$vcov[vc$grp == "Residual"]
  r2_m <- var_f / (var_f + var_g + var_e)
  r2_c <- (var_f + var_g) / (var_f + var_g + var_e)

  fr <- as_regression_frame(fit, model_id = "M1")
  fs <- fr$info$fit_stats
  expect_equal(fs$r2_marginal, r2_m, tolerance = 1e-6)
  expect_equal(fs$r2_conditional, r2_c, tolerance = 1e-6)
})


# ---- 4. Token vocabulary accepts the new tokens -------------------------

test_that(".regression_tokens$show_fit_stats includes the two new tokens", {
  toks <- spicy:::.regression_tokens$show_fit_stats
  expect_true("r2_marginal" %in% toks)
  expect_true("r2_conditional" %in% toks)
})

test_that("validate_show_fit_stats accepts r2_marginal + r2_conditional", {
  expect_silent(
    spicy:::validate_show_fit_stats(c("nobs", "r2_marginal", "r2_conditional"))
  )
})


# ---- 5. Renderer label + precision --------------------------------------

test_that("fit_stat_label() returns the APA-style label for the two tokens", {
  expect_identical(spicy:::fit_stat_label("r2_marginal"), "R² (marginal)")
  expect_identical(spicy:::fit_stat_label("r2_conditional"), "R² (conditional)")
})


# ---- 6. Default class-aware show_fit_stats picks Nakagawa for mixed -----

test_that("default show_fit_stats for lmer includes Nakagawa R^2 + AIC + BIC", {
  skip_if_not_installed("performance")
  fit <- .fit_lmer_ns()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "n", fixed = TRUE)
  expect_match(combined, "R² (marginal)", fixed = TRUE)
  expect_match(combined, "R² (conditional)", fixed = TRUE)
  expect_match(combined, "AIC", fixed = TRUE)
  expect_match(combined, "BIC", fixed = TRUE)
})

test_that("default show_fit_stats for lme includes Nakagawa R^2 + AIC + BIC", {
  skip_if_not_installed("performance")
  fit <- .fit_lme_ns()
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "R² (marginal)", fixed = TRUE)
  expect_match(combined, "R² (conditional)", fixed = TRUE)
})


# ---- 7. lm / glm do NOT pick up Nakagawa (regression guard) -------------

test_that("lm output still uses classical R^2, NOT Nakagawa", {
  fit <- lm(mpg ~ wt + cyl, data = mtcars)
  out <- capture.output(print(table_regression(fit)))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "R²", fixed = TRUE)
  expect_false(grepl("R² (marginal)", combined, fixed = TRUE))
  expect_false(grepl("R² (conditional)", combined, fixed = TRUE))
})


# ---- 8. Graceful fallback: NA when performance is unavailable -----------

test_that(".nakagawa_r2 returns NA list when performance is missing", {
  # Simulate performance-missing by stubbing requireNamespace.
  with_mocked_bindings(
    {
      out <- spicy:::.nakagawa_r2(list()) # input doesn't matter
      expect_true(is.list(out))
      expect_true(is.na(out$marginal))
      expect_true(is.na(out$conditional))
    },
    requireNamespace = function(...) FALSE,
    .package = "base"
  )
})


# ---- Self-impl coverage gate --------------------------------------------

test_that("self-impl handles Gaussian lmer without falling through to performance", {
  skip_if_not_installed("lme4")
  fit <- .fit_lmer_ns()
  comps <- spicy:::.nakagawa_components(fit)
  expect_true(!is.null(comps))
  expect_identical(comps$family, "gaussian")
})

test_that("self-impl handles Bernoulli glmer without falling through", {
  skip_if_not_installed("lme4")
  set.seed(1)
  n <- 300
  g <- factor(rep(1:15, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(15)[g]
  y <- rbinom(n, 1, plogis(0.5 + 0.8 * x + b0))
  fit <- lme4::glmer(y ~ x + (1 | g), family = binomial)
  comps <- spicy:::.nakagawa_components(fit)
  expect_true(!is.null(comps))
  expect_identical(comps$family, "binomial")
  expect_identical(comps$link, "logit")
})

test_that("a cbind() binomial gets the R^2 of its expanded 0/1 rows", {
  skip_if_not_installed("lme4")
  fit <- .fit_glmer_ns() # cbpp uses cbind(succ, fail)
  expect_false(is.null(spicy:::.nakagawa_components(fit)))
  out <- spicy:::.nakagawa_r2(fit)
  # The closed form on the expanded rows, from the fit's own parameters:
  # pi^2 / 3 whatever the trials (Nakagawa et al. 2017, Table 2 p. 6),
  # the linear predictor repeated once per trial.
  d <- lme4::cbpp
  lp <- rep(stats::predict(fit, re.form = NA), d$size)
  vf <- stats::var(lp)
  vg <- as.numeric(lme4::VarCorr(fit)$herd)
  tot <- vf + vg + pi^2 / 3
  expect_equal(out$marginal, vf / tot, tolerance = 1e-10)
  expect_equal(out$conditional, (vf + vg) / tot, tolerance = 1e-10)
  # Proportions with the trials as weights: the same model, the same R^2.
  d$p <- d$incidence / d$size
  pw <- suppressMessages(suppressWarnings(lme4::glmer(
    p ~ period + (1 | herd),
    data = d,
    weights = size,
    family = binomial
  )))
  expect_equal(spicy:::.nakagawa_r2(pw), out, tolerance = 1e-6)
  # The ICC as well: the latent variance of the link, not divided by the
  # trials.
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(
    fr$info$random_effects$icc,
    vg / (vg + pi^2 / 3),
    tolerance = 1e-10
  )
})

test_that("a Conway-Maxwell binomial fit gets no R^2", {
  # insight takes the binomial branch for this family whatever its
  # dispersion: the family alone decides, so a stand-in object suffices.
  fit <- structure(
    list(family = list(family = "combinomial", link = "logit")),
    class = c("glm", "lm")
  )
  expect_identical(
    spicy:::.nakagawa_r2(fit),
    list(marginal = NA_real_, conditional = NA_real_)
  )
})

test_that("a beta-binomial glmmTMB fit gets no R^2, the binomial keeps its own", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  d <- lme4::cbpp
  bb <- suppressWarnings(glmmTMB::glmmTMB(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = d,
    family = glmmTMB::betabinomial()
  ))
  bi <- glmmTMB::glmmTMB(
    cbind(incidence, size - incidence) ~ period + (1 | herd),
    data = d,
    family = binomial
  )
  expect_identical(
    spicy:::.nakagawa_r2(bb),
    list(marginal = NA_real_, conditional = NA_real_)
  )
  # The binomial keeps the R^2 of its expanded 0/1 rows, as glmer gives
  # it for the same model.
  expect_equal(
    spicy:::.nakagawa_r2(bi),
    spicy:::.nakagawa_r2(.fit_glmer_ns()),
    tolerance = 1e-5
  )
  fs <- as_regression_frame(bb)$info$fit_stats
  expect_true(is.na(fs$r2_marginal) && is.na(fs$r2_conditional))
  # Alone, the table has no R^2 row; beside the binomial, a dash.
  r2_lines <- function(x) {
    out <- utils::capture.output(print(suppressWarnings(x)))
    grep("R² (", out, fixed = TRUE, value = TRUE)
  }
  expect_length(r2_lines(table_regression(bb)), 0L)
  two <- r2_lines(table_regression(list(Binomial = bi, BetaBin = bb)))
  expect_length(two, 2L)
  expect_true(all(endsWith(trimws(two), "–")))
})

test_that("beta and ordered beta glmmTMB fits get no R^2", {
  skip_if_not_installed("glmmTMB")
  set.seed(3)
  d <- data.frame(g = factor(rep(1:20, each = 10)), x = stats::rnorm(200))
  p <- stats::plogis(0.3 + 0.4 * d$x + stats::rnorm(20, sd = 0.3)[d$g])
  d$y <- stats::rbeta(200, p * 6, (1 - p) * 6)
  d$o <- d$y
  d$o[seq(1, 200, by = 13)] <- 0
  d$o[seq(7, 200, by = 13)] <- 1
  fits <- list(
    beta = glmmTMB::glmmTMB(
      y ~ x + (1 | g),
      data = d,
      family = glmmTMB::beta_family()
    ),
    ordbeta = glmmTMB::glmmTMB(
      o ~ x + (1 | g),
      data = d,
      family = glmmTMB::ordbeta()
    )
  )
  for (fit in fits) {
    expect_identical(
      spicy:::.nakagawa_r2(fit),
      list(marginal = NA_real_, conditional = NA_real_)
    )
    fs <- as_regression_frame(fit)$info$fit_stats
    expect_true(is.na(fs$r2_marginal) && is.na(fs$r2_conditional))
    out <- utils::capture.output(print(table_regression(fit)))
    expect_length(grep("R² (", out, fixed = TRUE), 0L)
  }
})

test_that("the other glmmTMB families keep the R^2 of performance", {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  set.seed(7)
  d <- data.frame(g = factor(rep(1:25, each = 12)), x = stats::rnorm(300))
  eta <- 0.2 + 0.5 * d$x + stats::rnorm(25, sd = 0.6)[d$g]
  d$yc <- eta + stats::rnorm(300)
  d$yb <- stats::rbinom(300, 1, stats::plogis(eta))
  d$yp <- stats::rpois(300, exp(eta))
  d$yn <- stats::rnbinom(300, mu = exp(eta), size = 2)
  d$yg <- stats::rgamma(300, shape = 3, rate = 3 / exp(eta))
  fits <- list(
    glmmTMB::glmmTMB(yc ~ x + (1 | g), data = d),
    glmmTMB::glmmTMB(yb ~ x + (1 | g), data = d, family = binomial),
    glmmTMB::glmmTMB(yp ~ x + (1 | g), data = d, family = poisson),
    glmmTMB::glmmTMB(yn ~ x + (1 | g), data = d, family = glmmTMB::nbinom2),
    glmmTMB::glmmTMB(yg ~ x + (1 | g), data = d, family = Gamma("log"))
  )
  for (fit in fits) {
    oracle <- performance::r2_nakagawa(fit, verbose = FALSE)
    out <- spicy:::.nakagawa_r2(fit)
    expect_true(is.finite(out$marginal) && is.finite(out$conditional))
    expect_equal(
      out$marginal,
      as.numeric(oracle$R2_marginal),
      tolerance = 1e-10
    )
    expect_equal(
      out$conditional,
      as.numeric(oracle$R2_conditional),
      tolerance = 1e-10
    )
  }
})

test_that("the performance fallback prints nothing on a singular fit", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  set.seed(1)
  d <- data.frame(
    x = rnorm(200),
    g = factor(sample(letters[1:10], 200, TRUE)),
    k = sample(1:30, 200, TRUE)
  )
  d$y <- rbinom(200, d$k, stats::plogis(-0.5 + 0.8 * d$x))
  fit <- suppressMessages(suppressWarnings(lme4::glmer(
    cbind(y, k - y) ~ x + (1 | g),
    data = d,
    family = binomial
  )))
  out <- utils::capture.output(r2 <- spicy:::.nakagawa_r2(fit))
  expect_identical(out, character(0))
  expect_true(is.finite(r2$marginal))
})

test_that("self-impl handles Poisson(log) glmer without falling through", {
  skip_if_not_installed("lme4")
  set.seed(2)
  n <- 300
  g <- factor(rep(1:15, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(15, 0, 0.3)[g]
  y <- rpois(n, exp(1 + 0.3 * x + b0))
  fit <- lme4::glmer(y ~ x + (1 | g), family = poisson)
  comps <- spicy:::.nakagawa_components(fit)
  expect_true(!is.null(comps))
  expect_identical(comps$family, "poisson")
})

test_that("self-impl matches oracle for Poisson(log) glmer", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  set.seed(2)
  n <- 300
  g <- factor(rep(1:15, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(15, 0, 0.3)[g]
  y <- rpois(n, exp(1 + 0.3 * x + b0))
  fit <- lme4::glmer(y ~ x + (1 | g), family = poisson)
  out <- spicy:::.nakagawa_r2(fit)
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(out$marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-10)
  expect_equal(
    out$conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-10
  )
})

test_that("self-impl matches oracle for RANDOM-SLOPE Poisson(log) glmer", {
  # Phase 7c25 regression guard: the Poisson lognormal baseline lambda
  # must use the NULL model's random-INTERCEPT variance, not the full
  # design-averaged Z W Z' / n accumulation (which over-counts the slope
  # variance + intercept-slope covariance for (x | g) structures). The
  # (1 | g) test above can't catch this -- both forms coincide there.
  skip_if_not_installed("lme4")
  skip_if_not_installed("performance")
  set.seed(7)
  n <- 600
  g <- factor(rep(1:30, length.out = n))
  x <- rnorm(n)
  b0 <- rnorm(30, 0, 0.5)
  b1 <- rnorm(30, 0, 0.3)
  y <- rpois(n, exp(0.8 + 0.3 * x + b0[g] + b1[g] * x))
  fit <- suppressWarnings(lme4::glmer(
    y ~ x + (x | g),
    family = poisson,
    control = lme4::glmerControl(check.conv.singular = "ignore")
  ))
  skip_if(lme4::isSingular(fit), "fit was singular this round")
  out <- spicy:::.nakagawa_r2(fit)
  oracle <- performance::r2_nakagawa(fit)
  expect_equal(out$marginal, as.numeric(oracle$R2_marginal), tolerance = 1e-8)
  expect_equal(
    out$conditional,
    as.numeric(oracle$R2_conditional),
    tolerance = 1e-8
  )
})

test_that(".nakagawa_supported_family accepts a binomial with trials", {
  skip_if_not_installed("lme4")
  fit <- .fit_glmer_ns()
  expect_true(spicy:::.nakagawa_supported_family(fit))
})

test_that(".nakagawa_supported_family accepts Gaussian + Bernoulli + Poisson(log)", {
  expect_true(spicy:::.nakagawa_supported_family(
    lm(mpg ~ wt, data = mtcars)
  )) # Gaussian (any LM/GLM with gaussian family)
  expect_true(spicy:::.nakagawa_supported_family(
    glm(am ~ mpg, data = mtcars, family = binomial)
  )) # Bernoulli
  expect_true(spicy:::.nakagawa_supported_family(
    glm(cyl ~ mpg, data = mtcars, family = poisson)
  )) # Poisson(log)
})


# ---- 9. User-supplied show_fit_stats overrides the default --------------

test_that("user-supplied show_fit_stats wins over the mixed-default", {
  skip_if_not_installed("lme4")
  fit <- .fit_lmer_ns()
  out <- capture.output(print(
    table_regression(fit, show_fit_stats = c("nobs", "aic"))
  ))
  combined <- paste(out, collapse = "\n")
  expect_match(combined, "n", fixed = TRUE)
  expect_match(combined, "AIC", fixed = TRUE)
  expect_false(grepl("R² (marginal)", combined, fixed = TRUE))
  expect_false(grepl("R² (conditional)", combined, fixed = TRUE))
})

test_that("the R^2 of Nakagawa is computed only when the table shows it", {
  skip_if_not_installed("lme4")
  fit <- .fit_lmer_ns()
  calls <- 0L
  local_mocked_bindings(.nakagawa_r2 = function(fit, pos = NULL) {
    calls <<- calls + 1L
    list(marginal = 0.5, conditional = 0.6)
  })
  # The R^2 of a Poisson or a glmmTMB fit refits the null model: a table
  # without its rows does not pay for it.
  table_regression(fit, show_fit_stats = c("nobs", "aic"))
  table_regression(fit, show_fit_stats = FALSE)
  expect_identical(calls, 0L)
  table_regression(fit, show_fit_stats = c("nobs", "r2_conditional"))
  expect_identical(calls, 1L)
  table_regression(fit)
  expect_identical(calls, 2L)
  # A frame built outside a table computes it.
  as_regression_frame(fit)
  expect_identical(calls, 3L)
})

test_that("a Poisson glmer with an offset: one ICC and R^2, however written", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- glmmTMB::Owls
  # The same model, the offset as an argument or in the formula, and the
  # exposure counted in another unit (only the intercept moves).
  fit_at <- function(u, in_formula) {
    d$E <- d$BroodSize * u
    if (in_formula) {
      lme4::glmer(
        SiblingNegotiation ~
          FoodTreatment + ArrivalTime + offset(log(E)) + (1 | Nest),
        family = poisson,
        data = d
      )
    } else {
      lme4::glmer(
        SiblingNegotiation ~ FoodTreatment + ArrivalTime + (1 | Nest),
        offset = log(E),
        family = poisson,
        data = d
      )
    }
  }
  # Nakagawa et al. (2017, eqs 5.8-5.9): lambda = E[y] = exp(b0 + s2 / 2),
  # b0 and s2 from the intercept-only model, fitted here by hand.
  null <- lme4::glmer(
    SiblingNegotiation ~ 1 + (1 | Nest),
    family = poisson,
    data = d
  )
  lambda <- exp(
    lme4::fixef(null)[[1L]] + 0.5 * as.numeric(lme4::VarCorr(null)$Nest)
  )
  ref <- fit_at(1, TRUE)
  vg <- as.numeric(lme4::VarCorr(ref)$Nest)
  # sigma^2_f = var(sum_h b_h x_hij) (eq. 2.6): the offset has no
  # coefficient and stays out.
  vf <- stats::var(drop(lme4::getME(ref, "X") %*% lme4::fixef(ref)))
  vd <- log1p(1 / lambda)
  for (u in c(1, 10)) {
    for (in_formula in c(TRUE, FALSE)) {
      fr <- as_regression_frame(fit_at(u, in_formula), model_id = "M1")
      info <- sprintf("unit %g, offset in the formula: %s", u, in_formula)
      expect_equal(
        fr$info$random_effects$icc,
        vg / (vg + vd),
        tolerance = 1e-6,
        info = info
      )
      expect_equal(
        fr$info$fit_stats$r2_marginal,
        vf / (vf + vg + vd),
        tolerance = 1e-6,
        info = info
      )
      expect_equal(
        fr$info$fit_stats$r2_conditional,
        (vf + vg) / (vf + vg + vd),
        tolerance = 1e-6,
        info = info
      )
    }
  }
})

test_that("a Poisson glmmTMB fit gets the native R^2, offset or not", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  d <- glmmTMB::Owls
  # Without an offset, the native path matches performance (it failed on
  # the parts of glmmTMB's fixef() and VarCorr() and fell back to it).
  f0 <- glmmTMB::glmmTMB(
    SiblingNegotiation ~ FoodTreatment + ArrivalTime + (1 | Nest),
    family = poisson,
    data = d
  )
  expect_false(is.null(spicy:::.nakagawa_components(f0)))
  skip_if_not_installed("performance")
  p0 <- performance::r2_nakagawa(f0, verbose = FALSE)
  expect_equal(
    unlist(spicy:::.nakagawa_r2(f0), use.names = FALSE),
    c(p0$R2_marginal, p0$R2_conditional),
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
  # With an offset, both writings and two exposure units give the values
  # of the hand calculation (null model without the offset, var(X b)).
  null <- lme4::glmer(
    SiblingNegotiation ~ 1 + (1 | Nest),
    family = poisson,
    data = d
  )
  lambda <- exp(
    lme4::fixef(null)[[1L]] + 0.5 * as.numeric(lme4::VarCorr(null)$Nest)
  )
  for (u in c(1, 10)) {
    d$E <- d$BroodSize * u
    fits <- list(
      glmmTMB::glmmTMB(
        SiblingNegotiation ~ FoodTreatment + ArrivalTime + (1 | Nest),
        offset = log(E),
        family = poisson,
        data = d
      ),
      glmmTMB::glmmTMB(
        SiblingNegotiation ~
          FoodTreatment + ArrivalTime + offset(log(E)) + (1 | Nest),
        family = poisson,
        data = d
      )
    )
    for (f in fits) {
      vf <- stats::var(drop(
        glmmTMB::getME(f, "X") %*% glmmTMB::fixef(f)$cond
      ))
      vg <- as.numeric(glmmTMB::VarCorr(f)$cond$Nest)
      vd <- log1p(1 / lambda)
      expect_equal(
        unlist(spicy:::.nakagawa_r2(f), use.names = FALSE),
        c(vf, vf + vg) / (vf + vg + vd),
        tolerance = 1e-5
      )
    }
  }
})

test_that("a negative-binomial glmer with an offset: the R^2 of the unit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  d <- glmmTMB::Owls
  nb_at <- function(u) {
    d$E <- d$BroodSize * u
    suppressWarnings(lme4::glmer.nb(
      SiblingNegotiation ~
        FoodTreatment + ArrivalTime + offset(log(E)) + (1 | Nest),
      data = d
    ))
  }
  # Nakagawa et al. (2017, Table 1): ln(1 + 1/lambda + 1/theta), lambda
  # from the null model without the offset (sec. 5).
  ref <- nb_at(1)
  null <- suppressWarnings(lme4::glmer.nb(
    SiblingNegotiation ~ 1 + (1 | Nest),
    data = d
  ))
  lambda <- exp(
    lme4::fixef(null)[[1L]] + 0.5 * as.numeric(lme4::VarCorr(null)$Nest)
  )
  theta <- lme4::getME(ref, "glmer.nb.theta")
  vf <- stats::var(drop(lme4::getME(ref, "X") %*% lme4::fixef(ref)))
  vg <- as.numeric(lme4::VarCorr(ref)$Nest)
  vd <- log1p(1 / lambda + 1 / theta)
  for (u in c(1, 10)) {
    expect_equal(
      unlist(spicy:::.nakagawa_r2(nb_at(u)), use.names = FALSE),
      c(vf, vf + vg) / (vf + vg + vd),
      tolerance = 1e-3,
      info = sprintf("unit %g", u)
    )
  }
})

test_that("the offset is read off glmer and glmmTMB fits, however written", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # The fix rests on .fit_cond_offset(): if glmmTMB or lme4 moved the
  # offset, it would return NULL and the R^2 would depend on the unit
  # again without a word. Pin the value, row by row.
  d <- glmmTMB::Owls
  d$E <- d$BroodSize * 10
  rhs <- "FoodTreatment + ArrivalTime + (1 | Nest)"
  f_arg <- stats::as.formula(paste("SiblingNegotiation ~", rhs))
  f_in <- stats::as.formula(
    paste("SiblingNegotiation ~ offset(log(E)) +", rhs)
  )
  fits <- list(
    glmer_arg = lme4::glmer(
      f_arg,
      offset = log(E),
      family = poisson,
      data = d
    ),
    glmer_formula = lme4::glmer(f_in, family = poisson, data = d),
    tmb_arg = glmmTMB::glmmTMB(
      f_arg,
      offset = log(E),
      family = poisson,
      data = d
    ),
    tmb_formula = glmmTMB::glmmTMB(f_in, family = poisson, data = d)
  )
  for (nm in names(fits)) {
    expect_equal(
      spicy:::.fit_cond_offset(fits[[nm]]),
      log(d$E),
      tolerance = 1e-12,
      info = nm
    )
  }
  expect_null(spicy:::.fit_cond_offset(
    lme4::glmer(f_arg, family = poisson, data = d)
  ))
  expect_null(spicy:::.fit_cond_offset(
    glmmTMB::glmmTMB(f_arg, family = poisson, data = d)
  ))
})

test_that("the null model of Nakagawa is fitted on the rows of the model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  # lambda comes from the estimation sample: with missing values in a
  # predictor, the rows the model leaves out stay out of the null too, as
  # in performance.
  d <- glmmTMB::Owls
  set.seed(20261210)
  d$ArrivalTime[sample(nrow(d), 60)] <- NA
  f <- SiblingNegotiation ~ FoodTreatment + ArrivalTime + (1 | Nest)
  fits <- list(
    glmer = lme4::glmer(f, family = poisson, data = d),
    glmmTMB = glmmTMB::glmmTMB(f, family = poisson, data = d)
  )
  for (nm in names(fits)) {
    fit <- fits[[nm]]
    p <- performance::r2_nakagawa(fit, verbose = FALSE)
    expect_equal(
      unlist(spicy:::.nakagawa_r2(fit), use.names = FALSE),
      c(p$R2_marginal, p$R2_conditional),
      tolerance = 1e-8,
      ignore_attr = TRUE,
      info = nm
    )
  }
  fr <- as_regression_frame(fits$glmer, model_id = "M1")
  expect_equal(
    fr$info$random_effects$icc,
    performance::icc(fits$glmer, verbose = FALSE)$ICC_adjusted,
    tolerance = 1e-8
  )
})

test_that("the null model needs no data out of the reach of the call", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # The formula is made in one function, the data is local to another:
  # refitting the call on its data would fail, the model frame does not.
  rhs <- "FoodTreatment + ArrivalTime + offset(log(BroodSize)) + (1 | Nest)"
  make_formula <- function() {
    stats::as.formula(paste("SiblingNegotiation ~", rhs))
  }
  fit_locally <- function() {
    owls <- glmmTMB::Owls
    lme4::glmer(make_formula(), family = poisson, data = owls)
  }
  fit <- fit_locally()
  expect_no_warning(
    fr <- as_regression_frame(fit, model_id = "M1")
  )
  ref <- lme4::glmer(
    stats::as.formula(paste("SiblingNegotiation ~", rhs)),
    family = poisson,
    data = glmmTMB::Owls
  )
  fr_ref <- as_regression_frame(ref, model_id = "M1")
  expect_false(is.na(fr$info$random_effects$icc))
  expect_equal(fr$info$random_effects$icc, fr_ref$info$random_effects$icc)
  expect_equal(
    c(fr$info$fit_stats$r2_marginal, fr$info$fit_stats$r2_conditional),
    c(fr_ref$info$fit_stats$r2_marginal, fr_ref$info$fit_stats$r2_conditional)
  )
})

test_that("an R^2 left empty for want of a null is said once per table", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  d <- glmmTMB::Owls
  fit_with <- function(rhs) {
    lme4::glmer(
      stats::as.formula(paste(
        "SiblingNegotiation ~",
        rhs,
        "+ offset(log(BroodSize)) + (1 | Nest)"
      )),
      family = poisson,
      data = d
    )
  }
  m1 <- fit_with("FoodTreatment")
  m2 <- fit_with("ArrivalTime")
  local_mocked_bindings(.nakagawa_null_fit = function(...) NULL)
  for (layout in c("columns", "stacked")) {
    msgs <- character()
    withCallingHandlers(
      table_regression(list(m1, m2), layout = layout),
      spicy_fallback = function(w) {
        msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_length(msgs, 1L)
    expect_match(msgs, "left empty for Model 1, Model 2:", fixed = TRUE)
  }
})

test_that("the null model falls back to the call when the frame fails", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  fit <- lme4::glmer(
    SiblingNegotiation ~ FoodTreatment + (1 | Nest),
    family = poisson,
    data = glmmTMB::Owls
  )
  on_frame <- spicy:::.nakagawa_null_params_of(spicy:::.nakagawa_null_fit(fit))
  local_mocked_bindings(.nakagawa_null_on_frame = function(...) NULL)
  by_call <- spicy:::.nakagawa_null_fit(fit)
  expect_s4_class(by_call, "glmerMod")
  expect_equal(
    spicy:::.nakagawa_null_params_of(by_call),
    on_frame,
    tolerance = 1e-8
  )
})

test_that("a nested grouping of numeric columns gives the table of factors", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  # lme4's mmList evaluates `cl:sc` with `:` on the numbers and warns; the
  # matrices do not depend on it. The table says nothing and equals the
  # one fitted on factors.
  set.seed(16)
  d <- expand.grid(i = 1:10, cl = 1:6, sc = 1:12)
  d$x <- stats::rnorm(nrow(d))
  u_sc <- stats::rnorm(12, 0, 0.8)
  u_cl <- stats::rnorm(72, 0, 0.5)
  d$y <- 1 +
    0.4 * d$x +
    u_sc[d$sc] +
    u_cl[(d$sc - 1) * 6 + d$cl] +
    stats::rnorm(nrow(d))
  fit <- lme4::lmer(y ~ x + (1 | sc / cl), data = d)
  expect_no_warning(tab <- table_regression(fit))
  df <- d
  df$sc <- factor(df$sc)
  df$cl <- factor(df$cl)
  tab_fac <- table_regression(lme4::lmer(y ~ x + (1 | sc / cl), data = df))
  expect_identical(
    utils::capture.output(print(tab)),
    utils::capture.output(print(tab_fac))
  )
})

# ---- Prior weights -----------------------------------------------------

# 200 rows in 20 groups, with weights related to the predictor, so that the
# weighted and unweighted variances of the fixed part differ, and the same
# rows repeated `w` times.
.nkw_data <- function() {
  withr::local_seed(1)
  n <- 200
  d <- data.frame(id = factor(rep(1:20, each = 10)), x = stats::rnorm(n))
  u <- stats::rnorm(20, 0, 0.7)[d$id]
  d$w <- 1 + (abs(d$x) > 1) * 3 + (seq_len(n) %% 2)
  d$y <- 1 + 0.6 * d$x + u + stats::rnorm(n) / sqrt(d$w)
  mu <- exp(0.6 + 0.4 * d$x + 0.6 * u)
  d$count <- stats::rpois(n, mu)
  d$over <- stats::rnbinom(n, mu = mu, size = 2)
  d$time <- stats::rgamma(n, 3, 3 / mu)
  d
}

.nkw_expand <- function(d) d[rep(seq_len(nrow(d)), d$w), ]

# The two R-squared and the ICC, NA where the frame has none.
.nkw_stats <- function(fit) {
  r2 <- unlist(spicy:::.nakagawa_r2(fit))
  c(r2, icc = as_regression_frame(fit)$info$random_effects$icc)
}

test_that("counts as weights give the R-squared of the expanded rows (glmmTMB)", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed(
    "performance",
    .SPICY_MIN_VERSIONS[["performance"]]
  )
  skip_if_not_installed("insight", .SPICY_MIN_VERSIONS[["insight"]])
  d <- .nkw_data()
  e <- .nkw_expand(d)
  cases <- list(
    list(y ~ x + (1 | id), stats::gaussian()),
    list(count ~ x + (1 | id), stats::poisson()),
    # Two families read by performance.
    list(over ~ x + (1 | id), glmmTMB::nbinom2()),
    list(time ~ x + (1 | id), stats::Gamma("log"))
  )
  for (case in cases) {
    a <- glmmTMB::glmmTMB(case[[1L]], d, family = case[[2L]], weights = w)
    b <- glmmTMB::glmmTMB(case[[1L]], e, family = case[[2L]])
    # Measured gap: 1e-7.
    expect_equal(.nkw_stats(a), .nkw_stats(b), tolerance = 1e-4)
  }
})

test_that("counts as weights give the R-squared of the expanded rows (glmer)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed(
    "performance",
    .SPICY_MIN_VERSIONS[["performance"]]
  )
  skip_if_not_installed("insight", .SPICY_MIN_VERSIONS[["insight"]])
  d <- .nkw_data()
  e <- .nkw_expand(d)
  f <- count ~ x + (1 | id)
  # The square-root link is read by performance.
  for (fam in list(stats::poisson(), stats::poisson("sqrt"))) {
    a <- suppressWarnings(lme4::glmer(f, d, family = fam, weights = w))
    b <- suppressWarnings(lme4::glmer(f, e, family = fam))
    expect_equal(.nkw_stats(a), .nkw_stats(b), tolerance = 1e-3)
  }
  # A Gamma glmer has a scale, which changes with that of the weights.
  g <- suppressWarnings(lme4::glmer(
    time ~ x + (1 | id),
    d,
    family = stats::Gamma("log"),
    weights = w
  ))
  expect_true(all(is.na(.nkw_stats(g))))
})

test_that("the R-squared and the ICC of an lmer fit do not depend on the scale of the weights", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  d <- .nkw_data()
  d$w10 <- 10 * d$w
  d$v <- 3 / d$w
  f <- y ~ x + (1 | id)
  fit <- lme4::lmer(f, d, weights = w)
  ref <- .nkw_stats(fit)
  expect_equal(
    .nkw_stats(lme4::lmer(f, d, weights = w10)),
    ref,
    tolerance = 1e-4
  )
  # nlme's variance function: the same model, the same values.
  twin <- nlme::lme(
    y ~ x,
    d,
    random = ~ 1 | id,
    weights = nlme::varFixed(~v)
  )
  expect_equal(.nkw_stats(twin), ref, tolerance = 1e-4)
  # By hand, on the weights scaled to a mean of 1.
  w <- d$w / mean(d$w)
  lp <- stats::predict(fit, re.form = NA)
  var_f <- sum(w * (lp - stats::weighted.mean(lp, w))^2) / (nrow(d) - 1)
  var_g <- as.numeric(lme4::VarCorr(fit)$id)
  var_e <- stats::sigma(fit)^2 / mean(d$w)
  expect_equal(
    unname(ref),
    c(
      var_f / (var_f + var_g + var_e),
      (var_f + var_g) / (var_f + var_g + var_e),
      var_g / (var_g + var_e)
    ),
    tolerance = 1e-8
  )
})

test_that("without variance between groups, the R-squared is that of the weighted lm()", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .nkw_data()
  # The residuals of a regression on the groups have no group mean.
  d$y0 <- 0.6 * d$x + stats::residuals(stats::lm(y ~ x + id, d, weights = w))
  fit <- suppressMessages(lme4::lmer(y0 ~ x + (1 | id), d, weights = w))
  skip_if(as.numeric(lme4::VarCorr(fit)$id) > 1e-8)
  # The two differ by the denominators of the residual variance (n - 2
  # against n - 1), under 1 %.
  expect_equal(
    spicy:::.nakagawa_r2(fit)$marginal,
    summary(stats::lm(y0 ~ x, d, weights = w))$r.squared,
    tolerance = 0.01
  )
})
