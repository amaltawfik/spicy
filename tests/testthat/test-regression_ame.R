# `ame_type`: the quantity an AME row reports for a continuous predictor.
# The slope is avg_slopes(); "unit" and "sd" are avg_comparisons() from
# each observation's own value, pinned to marginaleffects with an explicit
# step and, where one exists, to the closed form of the ADR
# dev/decisions/2026-09-05-ame-slope-vs-unit-change.md.

ame_long <- function(fit, type, ...) {
  out <- suppressWarnings(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    ame_type = type,
    output = "long",
    ...
  ))
  out[out$estimate_type == "ame" & !(out$is_reference %in% TRUE), ]
}
ame_of <- function(fit, type, term = "x", ...) {
  a <- ame_long(fit, type, ...)
  a$estimate[a$term == term]
}
gap_unit <- function(x) data.frame(lo = x, hi = x + 1)
gap_sd <- function(x) data.frame(lo = x, hi = x + stats::sd(x))
oracle_cmp <- function(fit, gap, term = "x", ...) {
  o <- suppressWarnings(marginaleffects::avg_comparisons(
    fit,
    variables = stats::setNames(list(gap), term),
    ...
  ))
  o$estimate
}

make_ame_d <- function(seed = 3, n = 300) {
  set.seed(seed)
  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, TRUE)),
    g = factor(sample(1:15, n, TRUE)),
    cnt = rpois(n, 3),
    o = log(runif(n, 1, 3)),
    w = runif(n, 0.5, 2)
  )
  d$yb <- rbinom(
    n,
    1,
    plogis(-0.2 + 0.9 * d$x + 0.3 * d$z + 0.4 * (d$f == "b"))
  )
  d$yg <- rgamma(n, shape = 3, rate = 3 / exp(0.5 + 0.6 * d$x))
  d$yp <- rpois(n, exp(0.3 + 0.4 * d$x + d$o))
  d
}

test_that("ame_type on a Gamma log GLM matches the closed forms of the ADR", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  m <- glm(yg ~ x + f, family = Gamma(link = "log"), data = d)
  b <- unname(coef(m)["x"])
  mu <- fitted(m)
  expect_equal(ame_of(m, "slope"), b * mean(mu), tolerance = 1e-6)
  expect_equal(ame_of(m, "unit"), (exp(b) - 1) * mean(mu), tolerance = 1e-8)
  expect_equal(
    ame_of(m, "sd"),
    (exp(b * sd(d$x)) - 1) * mean(mu),
    tolerance = 1e-8
  )
  # marginaleffects' own forward step of 1, estimate and SE.
  orc <- marginaleffects::avg_comparisons(m, variables = list(x = 1))
  a <- ame_long(m, "unit")
  expect_equal(a$estimate[a$term == "x"], orc$estimate, tolerance = 1e-8)
  expect_equal(a$std.error[a$term == "x"], orc$std.error, tolerance = 1e-6)
  # The factor contrast is the same number under every value.
  fb <- vapply(
    c("slope", "unit", "sd"),
    function(t) ame_of(m, t, term = "fb"),
    numeric(1)
  )
  expect_equal(unname(fb[2:3]), unname(rep(fb[1], 2)), tolerance = 1e-10)
})

test_that("ame_type on a logit matches the closed form and marginaleffects", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  m <- glm(yb ~ x + z + f, family = binomial, data = d)
  eta <- predict(m)
  b <- unname(coef(m)["x"])
  s <- sd(d$x)
  expect_equal(
    ame_of(m, "unit"),
    mean(plogis(eta + b) - plogis(eta)),
    tolerance = 1e-8
  )
  expect_equal(
    ame_of(m, "sd"),
    mean(plogis(eta + b * s) - plogis(eta)),
    tolerance = 1e-8
  )
  expect_equal(ame_of(m, "sd"), oracle_cmp(m, gap_sd), tolerance = 1e-10)
  # The step is forward whatever the user's marginaleffects option says.
  old <- options(marginaleffects_contrast_direction = "center")
  on.exit(options(old), add = TRUE)
  expect_equal(
    ame_of(m, "unit"),
    mean(plogis(eta + b) - plogis(eta)),
    tolerance = 1e-8
  )
})

test_that("'sd' is avg_comparisons() with the SD of the estimation sample", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  # Rows the fit drops through another variable, x observed there.
  d$z[c(4, 9, 31)] <- NA
  d$x[c(4, 9, 31)] <- d$x[c(4, 9, 31)] + 6
  for (m in list(
    glm(yb ~ x + z, family = binomial, data = d),
    glm(yg ~ x + z, family = Gamma(link = "log"), data = d)
  )) {
    s <- sd(stats::model.frame(m)$x)
    orc <- marginaleffects::avg_comparisons(m, variables = list(x = s))
    a <- ame_long(m, "sd")
    expect_equal(a$estimate[a$term == "x"], orc$estimate, tolerance = 1e-10)
    expect_equal(a$std.error[a$term == "x"], orc$std.error, tolerance = 1e-8)
    # Neither the SD of the whole data nor marginaleffects' "sd" shortcut.
    whole <- marginaleffects::avg_comparisons(
      m,
      variables = list(x = sd(d$x))
    )
    short <- marginaleffects::avg_comparisons(m, variables = list(x = "sd"))
    expect_false(isTRUE(all.equal(orc$estimate, whole$estimate)))
    expect_false(isTRUE(all.equal(orc$estimate, short$estimate)))
  }
})

test_that("ame_type = 'unit' honors weights, interactions, transforms and counts", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  shift <- function(fit, v, by = 1) {
    nd <- d
    nd[[v]] <- nd[[v]] + by
    predict(fit, nd, type = "response") - fitted(fit)
  }
  mw <- suppressWarnings(glm(yb ~ x + z, binomial, d, weights = w))
  expect_equal(
    ame_of(mw, "unit"),
    stats::weighted.mean(shift(mw, "x"), d$w),
    tolerance = 1e-8
  )
  mi <- glm(yb ~ x * z, binomial, d)
  expect_equal(ame_of(mi, "unit"), mean(shift(mi, "x")), tolerance = 1e-8)
  d$xp <- exp(d$x)
  ml <- glm(yb ~ log(xp) + z, binomial, d)
  expect_equal(
    ame_of(ml, "unit", term = "log(xp)"),
    mean(shift(ml, "xp")),
    tolerance = 1e-8
  )
  mp <- glm(yb ~ poly(x, 2) + z, binomial, d)
  expect_equal(ame_of(mp, "unit"), mean(shift(mp, "x")), tolerance = 1e-8)
  mc <- glm(yb ~ cnt + z, binomial, d)
  expect_equal(
    ame_of(mc, "unit", term = "cnt"),
    mean(shift(mc, "cnt")),
    tolerance = 1e-8
  )
  # A variable present only in offset() has no AME row under any value.
  mo <- glm(yp ~ x + offset(o), poisson, d)
  expect_identical(ame_long(mo, "unit")$term, "x")
  expect_identical(ame_long(mo, "sd")$term, "x")
})

test_that("ame_type reaches mixed models, the robust glmmTMB path and multinom", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("nnet")
  d <- make_ame_d()
  mg <- lme4::glmer(yb ~ x + z + (1 | g), data = d, family = binomial)
  expect_equal(ame_of(mg, "unit"), oracle_cmp(mg, gap_unit), tolerance = 1e-8)
  mt <- glmmTMB::glmmTMB(yb ~ x + z + (1 | g), family = binomial, data = d)
  expect_equal(ame_of(mt, "sd"), oracle_cmp(mt, gap_sd), tolerance = 1e-8)
  # Under a cluster-robust matrix the estimate is the same number.
  expect_equal(
    ame_of(mt, "sd", vcov = "CR1", cluster = ~g),
    oracle_cmp(mt, gap_sd),
    tolerance = 1e-8
  )
  d$yo <- cut(
    0.8 * d$x + rlogis(nrow(d)),
    c(-Inf, -0.5, 0.7, Inf),
    labels = c("lo", "mid", "hi")
  )
  mn <- nnet::multinom(yo ~ x + z, data = d, trace = FALSE)
  orc <- marginaleffects::avg_comparisons(mn, variables = list(x = gap_unit))
  a <- ame_long(mn, "unit")
  a <- a[grepl("x$", a$term), ]
  expect_equal(
    sort(a$estimate),
    sort(orc$estimate[orc$term == "x"]),
    tolerance = 1e-8
  )
})

test_that("the closed-form lm path takes the step of ame_type", {
  skip_if_not_installed("clubSandwich")
  d <- make_ame_d()
  d$b01 <- as.numeric(d$z > 0)
  m <- lm(yg ~ x + b01 + f, data = d)
  b <- unname(coef(m)["x"])
  expect_equal(ame_of(m, "unit", vcov = "CR2", cluster = ~g), b)
  expect_equal(ame_of(m, "sd", vcov = "CR2", cluster = ~g), b * sd(d$x))
  # A 0/1 predictor stays the contrast of its two values.
  expect_equal(
    ame_of(m, "sd", term = "b01", vcov = "CR2", cluster = ~g),
    unname(coef(m)["b01"])
  )
})

test_that("a table without a continuous predictor, or a failure, under 'unit'", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  m <- glm(yb ~ f, family = binomial, data = d)
  expect_equal(
    ame_long(m, "unit")$estimate,
    ame_long(m, "slope")$estimate,
    tolerance = 1e-12
  )
  local_mocked_bindings(.spicy_avg_ame = function(...) stop("no step"))
  expect_warning(
    table_regression(m, show_columns = c("b", "ame"), ame_type = "unit"),
    "avg_comparisons",
    class = "spicy_fallback"
  )
})

test_that("ordinal fits with an offset step the predictor of ame_type", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("rms")
  d <- make_ame_d()
  d$yo <- cut(
    0.8 * d$x + rlogis(nrow(d)),
    c(-Inf, -0.5, 0.7, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  m <- MASS::polr(yo ~ x + offset(0.3 * z), data = d, Hess = TRUE)
  b <- unname(coef(m))
  eta <- b * d$x + 0.3 * d$z
  probs <- function(e) {
    cum <- t(plogis(outer(m$zeta, e, "-")))
    cbind(cum, 1) - cbind(0, cum)
  }
  expect_equal(
    ame_long(m, "unit")$estimate,
    unname(colMeans(probs(eta + b) - probs(eta))),
    tolerance = 1e-6
  )
  expect_equal(
    ame_long(m, "sd")$estimate,
    unname(colMeans(probs(eta + b * sd(d$x)) - probs(eta))),
    tolerance = 1e-6
  )
  # An ordinal lrm (category probabilities from its tails) gives polr's.
  ml <- rms::lrm(yo ~ x + z, data = d)
  mp <- MASS::polr(yo ~ x + z, data = d, Hess = TRUE)
  expect_equal(
    ame_long(ml, "unit")$estimate[1:3],
    ame_long(mp, "unit")$estimate[1:3],
    tolerance = 1e-5
  )
})

test_that("a Bayesian fit summarizes the draws of the requested quantity", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("collapse")
  d <- make_ame_d(n = 120)
  fit <- suppressWarnings(rstanarm::stan_glm(
    yb ~ x + z,
    family = binomial(),
    data = d,
    chains = 1,
    iter = 400,
    refresh = 0,
    seed = 11
  ))
  orc <- marginaleffects::posterior_draws(
    marginaleffects::avg_comparisons(fit, variables = list(x = gap_unit))
  )
  expect_equal(ame_of(fit, "unit"), stats::median(orc$draw), tolerance = 1e-8)
})

test_that("the note names the AME quantity under every ame_type", {
  skip_if_not_installed("marginaleffects")
  d <- make_ame_d()
  m <- glm(yb ~ x + f, family = binomial, data = d)
  note_of <- function(t, lang = "en") {
    old <- options(spicy.language = lang)
    on.exit(options(old))
    attr(
      table_regression(m, show_columns = c("b", "ame"), ame_type = t),
      "note"
    )
  }
  expect_match(note_of("slope"), "average slope (dY/dX)", fixed = TRUE)
  expect_match(note_of("unit"), "for a one-unit increase", fixed = TRUE)
  expect_match(
    note_of("sd"),
    "for a one-standard-deviation increase",
    fixed = TRUE
  )
  expect_match(
    note_of("unit", "fr"),
    "pour une unit\u00E9 de plus",
    fixed = TRUE
  )
  expect_match(
    note_of("sd", "fr"),
    "pour un \u00E9cart-type de plus",
    fixed = TRUE
  )
  # No continuous predictor, no sentence.
  mf <- glm(yb ~ f, family = binomial, data = d)
  nf <- attr(table_regression(mf, show_columns = c("b", "ame")), "note")
  expect_no_match(nf, "continuous predictor", fixed = TRUE)
})

test_that("ame_type without an AME column warns, and a bad value is refused", {
  d <- make_ame_d()
  m <- glm(yb ~ x, family = binomial, data = d)
  expect_warning(
    table_regression(m, ame_type = "unit"),
    class = "spicy_ignored_arg"
  )
  expect_error(
    table_regression(m, show_columns = c("b", "ame"), ame_type = "elasticity"),
    class = "spicy_invalid_input"
  )
})

test_that("a matrix column of the data raises no warning of data.table", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- MASS::birthwt[1:40, c("low", "age")]
  d$resp <- cbind(d$low, 1 - d$low)
  fit <- stats::glm(resp ~ age, data = d, family = stats::binomial)
  tab <- expect_no_warning_except_deprecated(
    table_regression(fit, show_columns = c("b", "ame"))
  )
  # The AME of the same response written with cbind().
  twin <- stats::glm(cbind(low, 1 - low) ~ age, data = d, family = binomial)
  ame <- function(x) x$estimate[x$estimate_type == "ame"]
  expect_equal(
    ame(as_regression_frame(fit, show_columns = "ame")$coefs),
    ame(as_regression_frame(twin, show_columns = "ame")$coefs),
    tolerance = 1e-10
  )
})

test_that("a fit without a residual df has its AME, without a standard error", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- data.frame(y = c(1, 3), x = c(0.5, 2))
  fits <- list(stats::lm(y ~ x, d), stats::glm(y ~ x, data = d))
  for (fit in fits) {
    expect_identical(stats::df.residual(fit), 0L)
    said <- character()
    out <- withCallingHandlers(
      table_regression(
        fit,
        show_columns = c("b", "ame", "ame_se", "ame_ci", "ame_p"),
        output = "long"
      ),
      warning = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_no_match(c("", said), "AME")
    ame <- out[out$estimate_type == "ame", ]
    expect_identical(ame$term, "x")
    expect_equal(ame$estimate, stats::coef(fit)[["x"]], tolerance = 1e-8)
    expect_true(all(is.na(ame[c("std.error", "conf.low", "p.value")])))
  }
})

test_that("a glmmTMB cbind() binomial AME is weighted by the trials", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  set.seed(7)
  n <- 200
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(1:10, n, TRUE)),
    size = sample(2:12, n, TRUE),
    pw = runif(n, 0.5, 2)
  )
  d$s <- rbinom(n, d$size, plogis(-0.3 + 0.7 * d$x))
  d$f <- d$size - d$s
  mt <- suppressWarnings(glmmTMB::glmmTMB(
    cbind(s, f) ~ x + (1 | g),
    family = binomial,
    data = d
  ))
  # The trials come from the response, whatever weights() returns.
  expect_identical(.spicy_ame_fit_wts(mt), as.numeric(d$size))
  # The random-effect variance is ~0 here: glm and glmer give the same
  # trial-weighted AME, and so does marginaleffects told the trials. The
  # conditional AME, the one avg_slopes() computes by default.
  ame_mt <- ame_of(mt, "slope", ame_re = "conditional")
  expect_equal(
    ame_mt,
    ame_of(glm(cbind(s, f) ~ x, family = binomial, data = d), "slope"),
    tolerance = 1e-8
  )
  mg <- suppressMessages(lme4::glmer(
    cbind(s, f) ~ x + (1 | g),
    family = binomial,
    data = d
  ))
  expect_equal(
    ame_mt,
    ame_of(mg, "slope", ame_re = "conditional"),
    tolerance = 1e-8
  )
  orc <- suppressWarnings(
    marginaleffects::avg_slopes(mt, variables = "x", wts = d$size)
  )
  expect_equal(ame_mt, orc$estimate, tolerance = 1e-10)
  # Prior weights multiply the trials.
  mw <- suppressWarnings(glmmTMB::glmmTMB(
    cbind(s, f) ~ x + (1 | g),
    family = binomial,
    data = d,
    weights = pw
  ))
  expect_equal(.spicy_ame_fit_wts(mw), d$size * d$pw)
  # A 0/1 response has no trials to read.
  d$yb <- as.integer(d$s > d$f)
  mb <- glmmTMB::glmmTMB(yb ~ x, family = binomial, data = d)
  expect_null(.glmmTMB_binomial_trials(mb))
})

# An ordinal outcome, an offset, and four kinds of predictor: numeric,
# factor, numeric 0/1 (avg_slopes() contrast "1 - 0") and logical
# ("TRUE - FALSE").
make_offset_ord_d <- function() {
  set.seed(3)
  n <- 300
  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n),
    f = factor(sample(c("a", "b", "c"), n, TRUE)),
    o = rnorm(n, 0, 0.5),
    b01 = rbinom(n, 1, 0.5)
  )
  d$lg <- d$z > 0
  d$yo <- cut(
    0.8 * d$x + 0.4 * (d$f == "b") + 0.5 * d$b01 + rlogis(n),
    c(-Inf, -0.5, 0.7, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d
}

test_that("the AME of a polr with an offset is right under every link", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("ordinal")
  d <- make_offset_ord_d()
  vars <- c("x", "f", "b01", "lg")
  for (lk in c("probit", "cloglog", "loglog", "cauchit")) {
    m <- MASS::polr(
      yo ~ x + f + b01 + lg + offset(o),
      data = d,
      Hess = TRUE,
      method = lk
    )
    # The oracle: avg_slopes() on the clm twin, whose predictions on new
    # data keep the offset, given polr's coefficients and the variance the
    # table reads, so the two fits' optimizers do not differ.
    cl <- ordinal::clm(
      yo ~ x + f + b01 + lg + offset(o),
      data = d,
      link = lk
    )
    th <- c(m$zeta, coef(m))
    expect_setequal(names(th), names(coef(cl)))
    cl$coefficients <- th[names(coef(cl))]
    cl$alpha <- m$zeta
    cl$beta <- coef(m)
    cl$vcov <- .fit_vcov(m)[names(coef(cl)), names(coef(cl))]
    ref <- as.data.frame(marginaleffects::avg_slopes(cl, variables = vars))
    ref_term <- ifelse(
      ref$term == "f",
      paste0("f", sub(" - a", "", ref$contrast, fixed = TRUE)),
      ifelse(ref$term == "lg", "lgTRUE", ref$term)
    )
    co <- as_regression_frame(m, show_columns = c("b", "ame"))$coefs
    co <- co[co$estimate_type == "ame" & !co$is_ref, ]
    i <- match(
      paste(co$term, co$outcome_level),
      paste(ref_term, ref$group)
    )
    expect_false(anyNA(i), info = lk)
    expect_identical(nrow(co), nrow(ref), info = lk)
    expect_lt(max(abs(co$estimate - ref$estimate[i])), 1e-8)
    expect_lt(max(abs(co$std_error - ref$std.error[i])), 1e-5)
  }
})

test_that("the offset AME of a predictor with no range steps by 1e-4", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  d <- make_offset_ord_d()
  # `two` is constant: it enters only through two:z, whose column is
  # 2 * z, and its numeric step cannot be a share of its range.
  d$two <- 2
  m <- MASS::polr(yo ~ two:z + offset(o), data = d, Hess = TRUE)
  a <- ame_long(m, "slope")
  a <- a[a$term == "two", ]
  # By hand: P(Y <= k) = plogis(zeta_k - b * two * z - o), whose
  # derivative in `two` is -b * z * dlogis(zeta_k - eta).
  b <- unname(coef(m))
  eta <- b * 2 * d$z + d$o
  dens <- dlogis(outer(m$zeta, eta, "-"))
  dp <- -b * d$z * t(rbind(dens, 0) - rbind(0, dens))
  expect_identical(a$outcome_level, levels(d$yo))
  expect_equal(a$estimate, unname(colMeans(dp)), tolerance = 1e-7)
})

test_that("an offset AME with a contrast it cannot rebuild warns", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  d <- make_offset_ord_d()
  # avg_slopes() reads a constant 1 as a 0/1 variable and reports a
  # "1 - 0" contrast, which no level of the data gives.
  d$one <- 1
  m <- MASS::polr(yo ~ one:z + offset(o), data = d, Hess = TRUE)
  w <- expect_warning(
    co <- as_regression_frame(m, show_columns = c("b", "ame"))$coefs,
    class = "spicy_fallback"
  )
  expect_match(conditionMessage(w), "with an offset cannot be computed")
  expect_match(conditionMessage(w), "no contrast \"1 - 0\" of `one`")
  expect_false(any(co$estimate_type == "ame"))
})

test_that("the offset AME takes t at finite df and checks its variance", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  d <- make_offset_ord_d()
  m <- MASS::polr(yo ~ x + f + offset(o), data = d, Hess = TRUE)
  tab <- as.data.frame(marginaleffects::avg_slopes(m, variables = c("x", "f")))
  z <- .ordinal_offset_ame(tab, m, NULL, 0.9, data = d)
  t20 <- .ordinal_offset_ame(tab, m, NULL, 0.9, df = 20, data = d)
  expect_identical(t20$estimate, z$estimate)
  expect_identical(t20$std.error, z$std.error)
  expect_equal(
    t20$p.value,
    2 * stats::pt(-abs(z$estimate / z$std.error), 20),
    tolerance = 1e-12
  )
  expect_equal(
    t20$conf.high - t20$estimate,
    stats::qt(0.95, 20) * z$std.error,
    tolerance = 1e-12
  )
  expect_equal(
    z$conf.high - z$estimate,
    stats::qnorm(0.95) * z$std.error,
    tolerance = 1e-12
  )
  # An unnamed variance of the right size is taken in the coefficients'
  # order; one of another size is an error.
  th <- c(names(coef(m)), names(m$zeta))
  v <- unname(.fit_vcov(m)[th, th])
  expect_equal(
    .ordinal_offset_ame(tab, m, v, 0.9, data = d)$std.error,
    z$std.error,
    tolerance = 1e-12
  )
  expect_error(
    .ordinal_offset_ame(tab, m, diag(2), 0.9, data = d),
    "variance matrix does not match"
  )
})
