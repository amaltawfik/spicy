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
    d$y <- eta + cos(5 * d$w) + stats::rnorm(n, sd = 0.5)
    d$k <- stats::rpois(n, exp(0.5 + eta))
    # A curve in the zero-inflation, then in the dispersion.
    zero <- stats::plogis(3 * sin(2 * d$z) - 0.5)
    d$zk <- stats::rpois(n, exp(1.5 + 0.3 * d$x)) * (stats::runif(n) > zero)
    d$s <- stats::rnorm(n, 0.5 * d$x, exp(0.6 * sin(2 * d$z)))
    # A curve in the count and another in the zero-inflation.
    d$zw <- stats::rpois(n, exp(1 + 0.3 * d$x + cos(5 * d$w))) *
      (stats::runif(n) > zero)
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

# The same model of y with the unpenalized columns of its smooths alone:
# glmmTMB puts them among those of the fixed effects. `others`: the terms it
# keeps, whose own columns are left out.
.sm_null <- function(fit, d, others = NULL) {
  X <- glmmTMB::getME(fit, "X")
  own <- grepl("^s\\(w\\)", colnames(X)) & "s(w)" %in% others
  d$X <- X[, !own, drop = FALSE]
  f <- stats::reformulate(c("0", "X", others), "y")
  glmmTMB::glmmTMB(f, d, REML = isTRUE(fit$modelInfo$REML))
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
  check <- function(f, ...) {
    lab <- paste(c(deparse1(f), ...), collapse = " ")
    # The column of x is both that of the term x and one of s(z, by = x).
    fit <- suppressMessages(glmmTMB::glmmTMB(f, d, ...))
    lrt <- .sm_lrt(fit)
    want <- .sm_lr(fit, .sm_null(fit, d))
    expect_equal(lrt$chi2, want, tolerance = 1e-6, label = lab)
    n <- length(glmmTMB::getME(fit, "theta"))
    expect_identical(lrt$df, n, label = lab)
    # A smooth is no random effect.
    expect_null(.sm_lrt(fit, "null_lrt"), label = lab)
  }
  check(y ~ x + s(z))
  check(y ~ x + s(z), REML = TRUE)
  check(y ~ x + s(z, k = 5, bs = "cr"))
  check(y ~ x + s(z, bs = "cc"))
  check(y ~ x + s(z, w))
  check(y ~ x + s(z, by = x))
  check(y ~ x + s(log(z + 1)))
  check(y ~ x + s(z) + s(w))
  check(y ~ x + s(z) + s(w), REML = TRUE)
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
  null_of <- function(f) {
    .sm_lrt(suppressMessages(glmmTMB::glmmTMB(f, d)))$null
  }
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
  smooth <- .sm_lr(fit, .sm_null(fit, d, "(1 | g)"))
  effects <- .sm_lr(fit, glmmTMB::glmmTMB(y ~ x + s(z), d))
  expect_gt(abs(smooth - effects), 5)
  expect_equal(.sm_lrt(fit)$chi2, smooth, tolerance = 1e-5)
  expect_identical(.sm_lrt(fit)$df, 1L)
  expect_equal(.sm_lrt(fit, "null_lrt")$chi2, effects, tolerance = 1e-5)
  expect_identical(.sm_lrt(fit, "null_lrt")$df, 1L)
  note <- .sm_note(fit, re_test = "lrt")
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
  at <- vapply(shown, function(s) regexpr(s, note, fixed = TRUE)[[1L]], 1L)
  expect_gt(at[[1L]], 0)
  expect_false(is.unsorted(at, strictly = TRUE))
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
  res <- .compute_re_term_tests(two, "lrt")
  expect_identical(res$group, c("s(z)", "s(w)"))
  want <- .sm_lr(two, .sm_null(two, d, "s(w)"))
  expect_equal(res$statistic[[1L]], want, tolerance = 1e-5)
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
  count <- function(ziformula) {
    glmmTMB::glmmTMB(zk ~ x, d, stats::poisson(), ziformula)
  }
  zi <- count(~ s(z))
  d$X <- glmmTMB::getME(zi, "Xzi")
  want <- .sm_lr(zi, count(~ 0 + X))
  expect_gt(want, 10)
  expect_equal(.sm_lrt(zi)$chi2, want, tolerance = 1e-5)
  disp <- glmmTMB::glmmTMB(s ~ x, d, dispformula = ~ s(z))
  d$X <- glmmTMB::getME(disp, "Xdisp")
  want <- .sm_lr(disp, glmmTMB::glmmTMB(s ~ x, d, dispformula = ~ 0 + X))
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
    map = list(theta = factor(c(1, 1, 2)))
  )
  terms <- names(tied$modelInfo$reStruc$condReStruc)
  expect_identical(terms, c("s(z)", "s(w)", "1 | g"))
  want <- .sm_lr(tied, .sm_null(tied, d, "(1 | g)"))
  expect_equal(.sm_lrt(tied)$chi2, want, tolerance = 1e-5)
  expect_identical(.sm_lrt(tied)$df, 1L)
  expect_null(.sm_lrt(tied, "null_lrt"))
  # A standard deviation held by `map` is not tested.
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

test_that("a smooth alone makes no mixed model", {
  skip_on_cran()
  d <- .sm_data()
  title <- function(...) {
    attr(table_regression(glmmTMB::glmmTMB(...)), "title")
  }
  expect_identical(title(y ~ x + s(z), d), "Linear regression: y")
  expect_identical(
    title(y ~ x + s(z) + (1 | g), d),
    "Linear mixed-effects regression: y"
  )
  expect_identical(
    title(zk ~ x, d, family = stats::poisson(), ziformula = ~ s(z)),
    "Zero-inflated Poisson regression: zk"
  )
})

test_that("the AME of a fit with a smooth follows its curve", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .sm_data()
  fit_of <- function(f) {
    glmmTMB::glmmTMB(f, d, family = stats::poisson())
  }
  ame <- function(fit, ...) {
    rows <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long",
      ...
    ))
    rows$estimate[rows$term == "x" & rows$estimate_type == "ame"]
  }
  # Under a log link, the AME of x is its coefficient times the mean of the
  # predictions.
  alone <- fit_of(k ~ x + s(z))
  want <- glmmTMB::fixef(alone)$cond[["x"]] * mean(stats::fitted(alone))
  expect_equal(ame(alone), want, tolerance = 1e-6)
  # mgcv estimates the coefficients at the maximum of the penalized
  # likelihood, glmmTMB at that of the marginal one.
  b <- mgcv::gam(k ~ x + s(z), stats::poisson(), d, method = "ML")
  want <- stats::coef(b)[["x"]] * mean(stats::fitted(b))
  expect_equal(ame(alone), want, tolerance = 0.01)
  # The predictions at zero, and those integrated over the random effects,
  # would leave the curve out.
  both <- fit_of(k ~ x + s(z) + (1 | g))
  expect_identical(.ame_re_resolve(both, NULL), "conditional")
  want <- glmmTMB::fixef(both)$cond[["x"]] * mean(stats::fitted(both))
  expect_equal(ame(both), want, tolerance = 1e-6)
  for (value in c("marginal", "zero")) {
    expect_error(
      ame(both, ame_re = value),
      "no smooth.",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  expect_warning(
    ame(alone, ame_re = "zero"),
    "no model has random effects",
    class = "spicy_ignored_arg"
  )
})

# The standard error of the average slope of `v`, from the variance glmmTMB
# gives to its predictions on both sides of each value.
.sm_slope_se <- function(fit, d, v, step = 1e-3) {
  moved <- function(by) {
    d[[v]] <- d[[v]] + by
    d
  }
  p <- stats::predict(
    fit,
    newdata = rbind(moved(-step / 2), moved(step / 2)),
    type = "response",
    se.fit = TRUE,
    cov.fit = TRUE
  )
  w <- rep(c(-1, 1), each = nrow(d)) / nrow(d) / step
  sqrt(drop(w %*% p$cov.fit %*% w))
}

test_that("the standard error of the AME counts the whole curve", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .sm_data()
  check <- function(fit, vars) {
    before <- .glmmTMB_state(fit$obj$env)
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long")
    )
    expect_identical(.glmmTMB_state(fit$obj$env), before)
    rows <- rows[rows$estimate_type == "ame", ]
    own <- rows$std.error[match(vars, rows$term)]
    want <- vapply(vars, function(v) .sm_slope_se(fit, d, v), numeric(1))
    # Up to 2e-4 apart: marginaleffects differentiates by finite differences.
    expect_equal(own, unname(want), tolerance = 7e-3)
  }
  # The effects of the groups, held fixed, do not enter a linear AME.
  check(glmmTMB::glmmTMB(y ~ x + s(z) + (1 | g), d), c("x", "z"))
  check(
    glmmTMB::glmmTMB(k ~ x + s(z), d, family = stats::poisson()),
    c("x", "z")
  )
  # A curve in each part.
  check(
    glmmTMB::glmmTMB(
      zw ~ x + s(w),
      d,
      family = stats::poisson(),
      ziformula = ~ s(z)
    ),
    c("x", "w", "z")
  )
  # `map` holds the fixed coefficients: those of the curve are estimated, and
  # the slope of x in a linear model is a constant.
  held <- function(formula, start, ...) {
    glmmTMB::glmmTMB(
      formula,
      d,
      ...,
      map = list(beta = factor(rep(NA, length(start)))),
      start = list(beta = start)
    )
  }
  check(held(k ~ s(z), c(0.8, 0), family = stats::poisson()), "z")
  fit <- held(y ~ x + s(z), c(0.5, 0.5, 0))
  check(fit, "z")
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long")
  )
  rows <- rows[rows$estimate_type == "ame" & rows$term == "x", ]
  expect_equal(rows$estimate, 0.5, tolerance = 1e-6)
  expect_identical(rows$std.error, NA_real_)
})

test_that("the variance of the coefficients of a smooth is that of the fit", {
  skip_on_cran()
  d <- .sm_data()
  for (REML in c(FALSE, TRUE)) {
    fit <- glmmTMB::glmmTMB(y ~ x + s(z), d, REML = REML)
    own <- .glmmTMB_smooth_coefs(fit)
    V <- .glmmTMB_smooth_vcov(fit, own)
    # The fixed coefficients, that of the dispersion, those of the curve.
    X <- cbind(
      as.matrix(glmmTMB::getME(fit, "X")),
      0,
      as.matrix(glmmTMB::getME(fit, "Z"))
    )
    expect_identical(dim(V), rep(ncol(X), 2L))
    p <- stats::predict(fit, newdata = d, se.fit = TRUE, cov.fit = TRUE)
    expect_equal(
      unname(X %*% V %*% t(X)),
      unname(as.matrix(p$cov.fit)),
      tolerance = 1e-6
    )
    # A fit read from a file has a TMB object to build again.
    file <- withr::local_tempfile(fileext = ".rds")
    saveRDS(fit, file)
    expect_equal(.glmmTMB_smooth_vcov(readRDS(file), own), V, tolerance = 1e-6)
  }
})

test_that("an AME whose variance cannot be computed is left empty and said", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- .sm_data()
  fit <- glmmTMB::glmmTMB(y ~ x + s(z), d)
  local_mocked_bindings(
    sdreport = function(...) stop("no joint precision"),
    .package = "TMB"
  )
  # Never the standard error of the unpenalized part alone.
  expect_warning(
    rows <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long")
    ),
    "Reason: no joint precision",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true("b" %in% tolower(rows$estimate_type))
  expect_false("ame" %in% tolower(rows$estimate_type))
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
