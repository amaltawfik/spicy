# ---------------------------------------------------------------------------
# The smooth terms of glmmTMB, `s()`: one standard deviation for the random
# coefficients of their penalized columns, no groups, and a likelihood-ratio
# test against their unpenalized part.
# ---------------------------------------------------------------------------

.sm_data <- function() {
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("mgcv")
  withr::with_seed(3, {
    n <- 300
    d <- data.frame(
      x = stats::rnorm(n),
      z = stats::runif(n, 0, 3),
      w = stats::runif(n),
      v = stats::rnorm(n),
      g = gl(20, 15)
    )
    eta <- 0.5 * d$x + sin(2 * d$z) + stats::rnorm(20, sd = 0.4)[d$g]
    d$y <- eta + stats::rnorm(n, sd = 0.5)
    d$k <- stats::rpois(n, exp(0.5 + eta))
    # A curve in the zero-inflation part, then in the dispersion.
    zero <- stats::plogis(2 * sin(2 * d$z) - 0.5)
    d$zk <- ifelse(stats::runif(n) < zero, 0L, d$k)
    d$s <- stats::rnorm(n, 0.5 * d$x, exp(0.6 * sin(2 * d$z)))
  })
  d
}

.sm_loglik <- function(f) as.numeric(stats::logLik(f))

test_that("a smooth has one row, its SD, under the name of its term", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  tab <- table_regression(fit, show_fit_stats = c("n_groups", "icc"))
  rows <- as.data.frame(table_regression(fit, output = "long"))
  re <- rows[startsWith(rows$term, "re::"), ]
  expect_setequal(
    re$term,
    c("re::s(z)::", "re::g::(Intercept)", "re::Residual::")
  )
  # glmmTMB's own numbers: the SD of the smooth is its first covariance
  # parameter, on the log scale.
  own <- re[re$term == "re::s(z)::", ]
  vc <- glmmTMB::VarCorr(fit)$cond
  sd <- attr(vc[[1L]], "stddev")[[1L]]
  expect_equal(own$estimate, sd, tolerance = 1e-10)
  V <- stats::vcov(fit, full = TRUE)
  se <- sqrt(diag(V))[startsWith(rownames(V), "theta_")][[1L]]
  expect_equal(own$std.error, sd * se, tolerance = 1e-8)
  expect_equal(
    c(own$conf.low, own$conf.high),
    sd * exp(c(-1, 1) * stats::qnorm(0.975) * se),
    tolerance = 1e-8
  )
  out <- paste(capture.output(print(tab)), collapse = "\n")
  expect_match(out, "\u03C3 s(z) ", fixed = TRUE)
  expect_match(out, "Groups (g)", fixed = TRUE)
  # "dummy" is glmmTMB's name for the group of a smooth.
  expect_no_match(out, "dummy", fixed = TRUE)
  # The ICC is that of the only grouping factor.
  sds <- c(attr(vc[[2L]], "stddev"), stats::sigma(fit))
  info <- as_regression_frame(fit)$info
  expect_equal(
    info$random_effects$icc,
    sds[[1L]]^2 / sum(sds^2),
    tolerance = 1e-10
  )
  expect_identical(info$n_groups, c(g = 20L))
  # `labels` names the variable of the term or the term.
  shown <- function(labels) {
    out <- capture.output(print(table_regression(fit, labels = labels)))
    paste(out, collapse = "\n")
  }
  expect_no_warning(out <- shown(c(z = "Time")))
  expect_match(out, "\u03C3 s(Time) ", fixed = TRUE)
  expect_no_warning(out <- shown(c("s(z)" = "Curve of time")))
  expect_match(out, "\u03C3 Curve of time ", fixed = TRUE)
})

# The same model with the unpenalized columns of its smooths alone: glmmTMB
# puts them among those of the fixed effects.
.sm_null <- function(fit, y) {
  X <- glmmTMB::getME(fit, "X")
  glmmTMB::glmmTMB(y ~ 0 + X, REML = isTRUE(fit$modelInfo$REML))
}

# Twice the gap between a fit and its null.
.sm_lr <- function(fit, null) 2 * (.sm_loglik(fit) - .sm_loglik(null))

# The test of the smooths of a fit, or that of its random effects.
.sm_lrt <- function(fit, test = "smooth_lrt") {
  as_regression_frame(fit)$info$random_effects[[test]]
}

.sm_note <- function(...) {
  gsub("\u00A0", " ", attr(table_regression(...), "note"), fixed = TRUE)
}

test_that("the LR test of a smooth is against its unpenalized part", {
  skip_on_cran()
  d <- .sm_data()
  forms <- list(
    y ~ x + s(z),
    y ~ x + s(z, k = 5, bs = "cr"),
    y ~ x + s(z, bs = "cc"),
    y ~ x + s(z, w),
    y ~ x + s(z, by = x),
    y ~ x + s(log(z + 1)),
    y ~ x + s(z) + s(w)
  )
  for (f in forms) {
    for (reml in c(FALSE, TRUE)) {
      lab <- paste(deparse1(f), reml)
      fit <- glmmTMB::glmmTMB(f, d, REML = reml)
      lrt <- .sm_lrt(fit)
      expect_equal(
        lrt$chi2,
        .sm_lr(fit, .sm_null(fit, d$y)),
        tolerance = 1e-6,
        label = lab
      )
      expect_identical(
        lrt$df,
        length(glmmTMB::getME(fit, "theta")),
        label = lab
      )
      # A smooth is no random effect.
      expect_null(.sm_lrt(fit, "null_lrt"), label = lab)
    }
  }
})

test_that("the LR test of a smooth is that of mgcv", {
  skip_on_cran()
  d <- .sm_data()
  # The null of a thin plate spline is a straight line.
  line <- .sm_loglik(stats::lm(y ~ x + z, d))
  for (f in list(y ~ x + s(z), y ~ x + s(z, k = 5, bs = "cr"))) {
    want <- 2 * (-mgcv::gam(f, data = d, method = "ML")$gcv.ubre[[1L]] - line)
    expect_gt(want, 20)
    fit <- glmmTMB::glmmTMB(f, d)
    expect_equal(.sm_lrt(fit)$chi2, want, tolerance = 1e-5)
    expect_match(
      .sm_note(fit),
      sprintf(
        paste0(
          "Smooth terms (ML): LR test vs their linear part alone, ",
          "\u03C7\u0304\u00B2(1) = %.2f, p < .001."
        ),
        want
      ),
      fixed = TRUE
    )
  }
})

test_that("the note says what the smooths are compared with", {
  skip_on_cran()
  d <- .sm_data()
  null_of <- function(f) .sm_lrt(glmmTMB::glmmTMB(f, d))$null
  # The variable of `by` has a column of its own.
  expect_identical(null_of(y ~ x + s(z, by = x)), "linear")
  expect_identical(null_of(y ~ x + s(z, w)), "linear")
  expect_identical(null_of(y ~ x + s(z, bs = "cc")), "none")
  expect_identical(null_of(y ~ x + s(z, m = 3)), "other")
  expect_identical(null_of(y ~ x + s(z) + s(w, bs = "cc")), "other")
  expect_match(
    .sm_note(glmmTMB::glmmTMB(y ~ x + s(z, bs = "cc"), d)),
    "Smooth terms (ML): LR test vs the regression without them, ",
    fixed = TRUE
  )
  expect_match(
    .sm_note(glmmTMB::glmmTMB(y ~ x + s(z, m = 3), d)),
    "Smooth terms (ML): LR test vs their unpenalized part alone, ",
    fixed = TRUE
  )
})

test_that("the smooths and the random effects have a test each", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  X <- glmmTMB::getME(fit, "X")
  smooth <- .sm_lr(fit, glmmTMB::glmmTMB(d$y ~ 0 + X + (1 | g), d))
  effects <- .sm_lr(fit, glmmTMB::glmmTMB(y ~ x + s(z), d))
  expect_gt(abs(smooth - effects), 5)
  expect_equal(.sm_lrt(fit)$chi2, smooth, tolerance = 1e-5)
  expect_identical(.sm_lrt(fit)$df, 1L)
  expect_equal(.sm_lrt(fit, "null_lrt")$chi2, effects, tolerance = 1e-5)
  expect_identical(.sm_lrt(fit, "null_lrt")$df, 1L)
  lines <- strsplit(.sm_note(fit, re_test = "lrt"), "\n")[[1L]]
  shown <- c(
    sprintf(
      paste0(
        "Random effects (ML): LR test vs linear regression with the smooth ",
        "terms, \u03C7\u0304\u00B2(1) = %.2f, p < .001."
      ),
      effects
    ),
    sprintf(
      paste0(
        "Smooth terms (ML): LR test vs their linear part alone, ",
        "\u03C7\u0304\u00B2(1) = %.2f, p < .001."
      ),
      smooth
    ),
    paste(
      "Random-effect p-values: LR test vs the reduced random structure,",
      "chi-bar-squared reference."
    ),
    paste(
      "Smooth-term p-values: LR test vs the unpenalized part of the term,",
      "chi-bar-squared reference."
    )
  )
  expect_identical(intersect(lines, shown), shown)
  # The tests of the rows are these.
  res <- .compute_re_term_tests(fit, "lrt")
  expect_identical(res$group, c("g", "s(z)"))
  expect_identical(res$term, c("(Intercept)", ""))
  expect_equal(res$statistic, c(effects, smooth), tolerance = 1e-5)
  expect_equal(res$df, c(1, 1))
  rows <- as.data.frame(
    table_regression(fit, re_test = "lrt", output = "long")
  )
  own <- rows[rows$term == "re::s(z)::", ]
  expect_equal(own$statistic, res$statistic[[2L]], tolerance = 1e-12)
  # Each smooth on its own, the others kept.
  two <- glmmTMB::glmmTMB(y ~ x + s(z) + s(w), d)
  X <- glmmTMB::getME(two, "X")
  res <- .compute_re_term_tests(two, "lrt")
  expect_identical(res$group, c("s(z)", "s(w)"))
  null <- glmmTMB::glmmTMB(d$y ~ 0 + X + s(w), d)
  expect_equal(res$statistic[[1L]], .sm_lr(two, null), tolerance = 1e-5)
  note <- .sm_note(two, re_test = "lrt")
  expect_match(note, "Smooth-term p-values: ", fixed = TRUE)
  expect_no_match(note, "Random-effect p-values: ", fixed = TRUE)
})

test_that("the two tests are written in French and by model", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  alone <- glmmTMB::glmmTMB(y ~ x + s(z), d, REML = TRUE)
  withr::local_options(spicy.language = "fr")
  note <- .sm_note(list(fit, alone), re_test = "lrt")
  chi <- function(x) sub(".", ",", sprintf("%.2f", x$chi2), fixed = TRUE)
  expect_match(
    note,
    sprintf(
      paste0(
        "Effets al\u00E9atoires (ML) : test du rapport de ",
        "vraisemblance contre la r\u00E9gression lin\u00E9aire avec les ",
        "termes liss\u00E9s, \u03C7\u0304\u00B2(1) = %s ; p < 0,001."
      ),
      chi(.sm_lrt(fit, "null_lrt"))
    ),
    fixed = TRUE
  )
  for (k in 1:2) {
    expect_match(
      note,
      sprintf(
        paste0(
          "Mod\u00E8le %d : termes liss\u00E9s (%s) : test du rapport de ",
          "vraisemblance contre la partie lin\u00E9aire de ces termes, ",
          "\u03C7\u0304\u00B2(1) = %s ; p < 0,001."
        ),
        k,
        c("ML", "REML")[[k]],
        chi(.sm_lrt(list(fit, alone)[[k]]))
      ),
      fixed = TRUE
    )
  }
  expect_match(
    note,
    paste0(
      "Valeurs p des termes liss\u00E9s : test du rapport de vraisemblance ",
      "contre la partie non p\u00E9nalis\u00E9e du terme"
    ),
    fixed = TRUE
  )
})

test_that("a smooth of another part is tested too", {
  skip_on_cran()
  d <- .sm_data()
  zi <- glmmTMB::glmmTMB(
    zk ~ x + z,
    d,
    family = stats::poisson(),
    ziformula = ~ s(z)
  )
  Z <- glmmTMB::getME(zi, "Xzi")
  null <- glmmTMB::glmmTMB(
    zk ~ x + z,
    d,
    family = stats::poisson(),
    ziformula = ~ 0 + Z
  )
  want <- .sm_lr(zi, null)
  expect_gt(want, 10)
  expect_equal(.sm_lrt(zi)$chi2, want, tolerance = 1e-5)
  disp <- glmmTMB::glmmTMB(s ~ x, d, dispformula = ~ s(z))
  D <- glmmTMB::getME(disp, "Xdisp")
  want <- .sm_lr(disp, glmmTMB::glmmTMB(s ~ x, d, dispformula = ~ 0 + D))
  expect_gt(want, 10)
  expect_equal(.sm_lrt(disp)$chi2, want, tolerance = 1e-5)
})

test_that("`map` keeps what it holds in the tests of a smooth", {
  skip_on_cran()
  d <- .sm_data()
  # One standard deviation for two smooths: one parameter to test, and no
  # null of the random effects, whose smooths would have one each.
  tied <- glmmTMB::glmmTMB(
    y ~ x + s(z) + s(w) + (1 | g),
    d,
    map = list(theta = factor(c(1, 2, 2)))
  )
  expect_identical(names(tied$modelInfo$reStruc$condReStruc)[[1L]], "1 | g")
  X <- glmmTMB::getME(tied, "X")
  want <- .sm_lr(tied, glmmTMB::glmmTMB(d$y ~ 0 + X + (1 | g), d))
  expect_equal(.sm_lrt(tied)$chi2, want, tolerance = 1e-5)
  expect_identical(.sm_lrt(tied)$df, 1L)
  expect_null(.sm_lrt(tied, "null_lrt"))
  # A standard deviation that `map` holds is not tested.
  held <- glmmTMB::glmmTMB(
    y ~ x + s(z),
    d,
    map = list(theta = factor(NA)),
    start = list(theta = 0)
  )
  expect_null(.sm_lrt(held))
  expect_null(.compute_re_term_tests(held, "lrt"))
})

test_that("the test of a smooth leaves the fit as it was", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  state <- function() {
    env <- fit$obj$env
    mget(grep("^(last\\.par|value\\.best)", ls(env), value = TRUE), envir = env)
  }
  before <- state()
  expect_true(all(c("last.par", "last.par.best") %in% names(before)))
  lrt <- .glmmTMB_smooth_lrt(fit)
  expect_identical(state(), before)
  # A fit read from a file has a TMB object to build again.
  file <- withr::local_tempfile(fileext = ".rds")
  saveRDS(fit, file)
  expect_equal(
    .glmmTMB_smooth_lrt(readRDS(file))$chi2,
    lrt$chi2,
    tolerance = 1e-6
  )
  # No log-likelihood, no test.
  fit$sdr$pdHess <- FALSE
  expect_null(.glmmTMB_smooth_lrt(fit))
})

test_that("a model without the curves that cannot be fitted is said", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z), d)
  # nlminb() stops before the optimum, or on an error.
  stopped <- function(...) {
    list(objective = 0, convergence = 1L, message = "false convergence (8)")
  }
  broken <- function(...) stop("NA/NaN gradient evaluation")
  for (nlminb in list(stopped, broken)) {
    local_mocked_bindings(nlminb = nlminb, .package = "stats")
    expect_warning(
      note <- .sm_note(list(fit, stats::lm(y ~ x, d))),
      paste0(
        "The LR test of the smooth terms is left out of the note for Model 1: ",
        "the model with their unpenalized part alone could not be fitted."
      ),
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_no_match(note, "Smooth terms", fixed = TRUE)
    expect_warning(
      tests <- .compute_re_term_tests(fit, "lrt"),
      "the reduced refit for smooth `s(z)` failed.",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_null(tests)
  }
})

test_that("the curve of a smooth counts with the fixed effects in R-squared", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  u <- glmmTMB::ranef(fit)$cond$g[as.character(d$g), 1L]
  var_f <- stats::var(stats::predict(fit) - u)
  var_g <- glmmTMB::VarCorr(fit)$cond$g[1L, 1L]
  total <- var_f + var_g + stats::sigma(fit)^2
  r2 <- .nakagawa_r2(fit)
  expect_equal(r2$marginal, var_f / total, tolerance = 1e-6)
  expect_equal(r2$conditional, (var_f + var_g) / total, tolerance = 1e-6)
  # A polynomial that follows the same curve.
  p <- .nakagawa_r2(glmmTMB::glmmTMB(y ~ x + poly(z, 8) + (1 | g), d))
  expect_equal(r2$marginal, p$marginal, tolerance = 0.03)
  # A smooth alone is no random effect.
  info <- as_regression_frame(glmmTMB::glmmTMB(y ~ x + s(z), d))$info
  expect_null(info$n_groups)
  expect_true(is.na(info$random_effects$icc))
  expect_true(is.na(info$random_effects$icc_omitted))
  expect_identical(
    info$random_effects$variance_components$group,
    c("s(z)", "Residual")
  )
})

test_that("a smooth has no cluster-robust variance", {
  skip_on_cran()
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d)
  for (cluster in list(NULL, d$g)) {
    expect_error(
      table_regression(fit, vcov = "CR0", cluster = cluster),
      "All the rows share the coefficients of `s(z)`",
      fixed = TRUE,
      class = "spicy_unsupported_vcov"
    )
  }
})
