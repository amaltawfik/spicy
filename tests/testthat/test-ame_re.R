# `ame_re` of table_regression(): the AME of a mixed model integrated over
# the random effects ("marginal", the default where the class computes
# it), conditional on their estimates ("conditional") or at zero
# ("zero"). Every oracle below is computed in the test, without the code
# of the package: the observed margins of a 2x2 design, the closed forms
# under the log and probit links, integrate(), a Monte-Carlo integral,
# and marginaleffects for "conditional" and "zero".

# The AME rows of a one-model table, by term.
ar_rows <- function(fit, ...) {
  lg <- suppressWarnings(suppressMessages(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  )))
  out <- as.data.frame(lg[lg$estimate_type == "ame" & !is.na(lg$estimate), ])
  rownames(out) <- out$term
  out
}

# Agresti (2019), Table 10.1: 1,144 persons answer two questions; the
# four counts rebuild the data, two rows per person.
ar_agresti <- function() {
  cnt <- c(n11 = 227, n10 = 132, n01 = 107, n00 = 678)
  tax <- rep(c(1, 1, 0, 0), cnt)
  liv <- rep(c(1, 0, 1, 0), cnt)
  n <- sum(cnt)
  list(
    cnt = cnt,
    n = n,
    d = data.frame(
      person = factor(rep(seq_len(n), 2)),
      question = rep(c(1, 0), each = n),
      y = c(tax, liv)
    )
  )
}

ar_ticks <- function() {
  d <- lme4::grouseticks
  d$hs <- (d$HEIGHT - mean(d$HEIGHT)) / stats::sd(d$HEIGHT)
  d
}

ar_sim <- function() {
  set.seed(11)
  G <- 30
  m <- 20
  d <- data.frame(
    g = factor(rep(seq_len(G), each = m)),
    x = rnorm(G * m),
    f = factor(sample(c("a", "b", "c"), G * m, TRUE))
  )
  u0 <- rnorm(G)[d$g]
  u1 <- rnorm(G, 0, 0.6)[d$g]
  d$yp <- rbinom(nrow(d), 1, pnorm(-0.3 + 0.8 * d$x + 0.4 * (d$f == "b") + u0))
  d$yl <- rbinom(nrow(d), 1, plogis(-0.3 + (0.8 + u1) * d$x + u0))
  d
}

test_that("Agresti Table 10.1: the marginal AME is the difference of the margins", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  a <- ar_agresti()
  fit <- lme4::glmer(
    y ~ question + (1 | person),
    family = binomial,
    nAGQ = 50,
    data = a$d
  )
  r <- ar_rows(fit)
  expect_gt(nrow(r), 0L)
  # The marginal probabilities of a 2x2 matched design are its observed
  # margins: their difference, (n10 - n01) / n = 25 / 1144, and its
  # matched-pairs standard error.
  cnt <- a$cnt
  p_diff <- unname((cnt["n10"] - cnt["n01"]) / a$n)
  se_pairs <- unname(
    sqrt((cnt["n10"] + cnt["n01"]) - (cnt["n10"] - cnt["n01"])^2 / a$n) / a$n
  )
  expect_equal(r["question", "estimate"], p_diff, tolerance = 1e-4)
  expect_equal(r["question", "std.error"], se_pairs, tolerance = 1e-3)
  # The integral by integrate(), at the estimates of the fit.
  b <- lme4::fixef(fit)
  s <- lme4::getME(fit, "theta")
  pm <- function(eta) {
    stats::integrate(
      function(v) stats::plogis(eta + s * v) * stats::dnorm(v),
      -Inf,
      Inf,
      rel.tol = 1e-12
    )$value
  }
  expect_equal(
    r["question", "estimate"],
    pm(b[[1]] + b[[2]]) - pm(b[[1]]),
    tolerance = 1e-7
  )
  # Pinned (nAGQ = 50; 100 nodes, the first number, suffice). The fit
  # differs a little from one platform to the other: the identities above
  # hold to their tolerance, the pinned values to a looser one.
  expect_identical(.ame_re_parts(fit)$nodes$n, 100L)
  expect_equal(r["question", "estimate"], 0.0218530, tolerance = 1e-3)
  expect_equal(r["question", "std.error"], 0.0134981, tolerance = 1e-4)
})

test_that("log link: the marginal mean is exp(eta + sigma^2 / 2)", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_ticks()
  fit <- lme4::glmer(
    TICKS ~ YEAR + hs + (1 | BROOD),
    family = poisson,
    nAGQ = 25,
    data = d
  )
  b <- lme4::fixef(fit)
  s2 <- lme4::getME(fit, "theta")^2
  eta <- drop(lme4::getME(fit, "X") %*% b)
  r <- ar_rows(fit)
  expect_gt(nrow(r), 0L)
  expect_equal(
    r["hs", "estimate"],
    mean(b[["hs"]] * exp(eta + s2 / 2)),
    tolerance = 1e-8
  )
  expect_equal(r["hs", "estimate"], -5.376646, tolerance = 1e-6)
  # The variance parameter in the delta method: larger than with the
  # fixed effects alone (1.2602 there).
  expect_equal(r["hs", "std.error"], 1.33681, tolerance = 1e-4)
  # The change for one unit, under the same closed form.
  u <- ar_rows(fit, ame_type = "unit")
  expect_equal(
    u["hs", "estimate"],
    mean(exp(eta + b[["hs"]] + s2 / 2) - exp(eta + s2 / 2)),
    tolerance = 1e-8
  )
  # A negative binomial glmer, log link too.
  nb <- suppressWarnings(lme4::glmer.nb(
    TICKS ~ YEAR + hs + (1 | BROOD),
    data = d
  ))
  bn <- lme4::fixef(nb)
  en <- drop(lme4::getME(nb, "X") %*% bn)
  expect_equal(
    ar_rows(nb)["hs", "estimate"],
    mean(bn[["hs"]] * exp(en + lme4::getME(nb, "theta")^2 / 2)),
    tolerance = 1e-8
  )
})

test_that("glmmTMB, log link: the closed form, and a robust joint matrix", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_ticks()
  fit <- glmmTMB::glmmTMB(
    TICKS ~ YEAR + hs + (1 | BROOD),
    family = poisson,
    data = d
  )
  b <- glmmTMB::fixef(fit)$cond
  s2 <- glmmTMB::VarCorr(fit)$cond$BROOD[1, 1]
  eta <- drop(stats::model.matrix(fit) %*% b)
  r <- ar_rows(fit)
  expect_gt(nrow(r), 0L)
  expect_equal(
    r["hs", "estimate"],
    mean(b[["hs"]] * exp(eta + s2 / 2)),
    tolerance = 1e-8
  )
  # Pinned on Windows; 1.32644 on Linux under the previous R release.
  expect_equal(r["hs", "std.error"], 1.32664, tolerance = 1e-3)
  # The model-based joint matrix given as a robust one: the same values,
  # so the parameters are aligned by name.
  p0 <- .ame_re_parts(fit)
  p1 <- .ame_re_parts(fit, stats::vcov(fit, full = TRUE))
  expect_equal(p1$V, p0$V)
  rc <- ar_rows(fit, vcov = "CR1")
  expect_equal(rc$estimate, r$estimate)
  expect_true(all(is.finite(rc$std.error)))
  expect_false(isTRUE(all.equal(rc$std.error, r$std.error)))
})

test_that("probit link: the marginal mean is pnorm(eta / sqrt(1 + sigma^2))", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  fit <- lme4::glmer(
    yp ~ x + f + (1 | g),
    family = binomial("probit"),
    data = d
  )
  b <- lme4::fixef(fit)
  k <- sqrt(1 + lme4::getME(fit, "theta")^2)
  X <- lme4::getME(fit, "X")
  r <- ar_rows(fit)
  expect_gt(nrow(r), 0L)
  expect_equal(
    r["x", "estimate"],
    mean(b[["x"]] * stats::dnorm(drop(X %*% b) / k) / k),
    tolerance = 1e-8
  )
  at <- function(lvl) {
    Xl <- X
    Xl[, c("fb", "fc")] <- 0
    if (lvl != "a") {
      Xl[, paste0("f", lvl)] <- 1
    }
    stats::pnorm(drop(Xl %*% b) / k)
  }
  expect_equal(r["fb", "estimate"], mean(at("b") - at("a")), tolerance = 1e-8)
  expect_equal(r["fc", "estimate"], mean(at("c") - at("a")), tolerance = 1e-8)
})

test_that("a random slope: the marginal AME of its variable by Monte Carlo", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  fit <- lme4::glmer(yl ~ x + (1 + x | g), family = binomial, data = d)
  r <- ar_rows(fit)
  expect_gt(nrow(r), 0L)
  # The slope of each observation, averaged over B draws of the two
  # correlated random effects: the mean over the draws and its
  # Monte-Carlo standard error.
  b <- lme4::fixef(fit)
  L <- t(chol(lme4::VarCorr(fit)$g))
  set.seed(20261209)
  B <- 1e5
  U <- L %*% matrix(rnorm(2 * B), 2)
  acc <- numeric(B)
  for (xi in d$x) {
    slope <- b[[2]] + U[2, ]
    acc <- acc + stats::dlogis(b[[1]] + U[1, ] + slope * xi) * slope
  }
  acc <- acc / nrow(d)
  mc_se <- stats::sd(acc) / sqrt(B)
  expect_lt(abs(r["x", "estimate"] - mean(acc)), 4 * mc_se)
})

test_that("conditional and zero are marginaleffects' two predictions", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  fit <- lme4::glmer(yl ~ x + f + (1 | g), family = binomial, data = d)
  cond <- ar_rows(fit, ame_re = "conditional")
  zero <- ar_rows(fit, ame_re = "zero")
  expect_gt(nrow(cond), 0L)
  me <- function(...) {
    out <- as.data.frame(suppressWarnings(
      marginaleffects::avg_slopes(fit, ...)
    ))
    out$term <- ifelse(
      out$term == "f",
      paste0("f", sub(" - .*$", "", out$contrast)),
      out$term
    )
    out[match(cond$term, out$term), ]
  }
  expect_equal(cond$estimate, me()$estimate, tolerance = 1e-10)
  expect_equal(cond$std.error, me()$std.error, tolerance = 1e-8)
  expect_equal(zero$estimate, me(re.form = NA)$estimate, tolerance = 1e-10)
  expect_equal(zero$std.error, me(re.form = NA)$std.error, tolerance = 1e-8)
})

test_that("identity link: the marginal AME is the AME at zero", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("nlme")
  skip_if_not_installed("marginaleffects")
  fl <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  rl <- ar_rows(fl)
  ml <- suppressWarnings(marginaleffects::avg_slopes(fl, re.form = NA))
  expect_equal(rl["Days", "estimate"], ml$estimate, tolerance = 1e-10)
  expect_equal(rl["Days", "std.error"], ml$std.error, tolerance = 1e-8)
  fe <- nlme::lme(
    Reaction ~ Days,
    random = ~ Days | Subject,
    data = lme4::sleepstudy
  )
  re <- ar_rows(fe)
  me <- suppressWarnings(marginaleffects::avg_slopes(fe, level = 0))
  expect_equal(re["Days", "std.error"], me$std.error, tolerance = 1e-8)
  expect_identical(.ame_re_effective(fe, "marginal"), "zero")
})

test_that("a stored Hessian and a recomputed one agree; nAGQ = 0 is refused", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  f1 <- lme4::glmer(yl ~ x + (1 | g), family = binomial, data = d)
  f2 <- lme4::glmer(
    yl ~ x + (1 | g),
    family = binomial,
    data = d,
    control = lme4::glmerControl(calc.derivs = FALSE)
  )
  expect_null(f2@optinfo$derivs$Hessian)
  expect_equal(.ame_re_parts(f2)$V, .ame_re_parts(f1)$V, tolerance = 1e-4)
  f0 <- lme4::glmer(yl ~ x + (1 | g), family = binomial, data = d, nAGQ = 0)
  expect_error(
    table_regression(f0, show_columns = c("b", "ame")),
    "ame_re = \"zero\"",
    class = "spicy_invalid_input"
  )
  expect_no_error(suppressWarnings(
    table_regression(f0, show_columns = c("b", "ame"), ame_re = "zero")
  ))
  expect_error(
    .ame_re_parts(f0),
    "refit with `nAGQ = 1`",
    class = "spicy_invalid_input"
  )
  # The Hessian is computed on the frame the fit keeps.
  gone <- f2
  gone@call$data <- quote(a_data_frame_that_does_not_exist)
  expect_equal(.ame_re_parts(gone)$V, .ame_re_parts(f2)$V, tolerance = 1e-8)
  # One remedy by cause, when the Hessian was not stored.
  local({
    local_mocked_bindings(spicy_pkg_available = function(pkg) FALSE)
    expect_error(
      .ame_re_parts(f2),
      "install numDeriv",
      class = "spicy_invalid_input"
    )
  })
  local({
    local_mocked_bindings(
      hessian = function(func, x, ...) matrix(NA_real_, length(x), length(x)),
      .package = "numDeriv"
    )
    err <- expect_error(
      .ame_re_parts(f2),
      "not finite",
      class = "spicy_invalid_input"
    )
    expect_false(grepl("refit", conditionMessage(err)))
  })
})

test_that("the values of each class, and the refusals", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  expect_identical(
    .reg_ame_re_values("glmerMod"),
    c("marginal", "conditional", "zero")
  )
  expect_identical(.reg_ame_re_values("stanreg"), "conditional")
  expect_identical(.reg_ame_re_values("lm"), character(0))
  d <- lme4::grouseticks
  zi <- glmmTMB::glmmTMB(
    TICKS ~ YEAR + (1 | BROOD),
    ziformula = ~1,
    family = poisson,
    data = d
  )
  expect_identical(.ame_re_resolve(zi, NULL), "conditional")
  expect_error(
    .ame_re_resolve(zi, "marginal"),
    "\"conditional\", \"zero\"",
    class = "spicy_invalid_input"
  )
  # The refusal names the condition the fit does not meet.
  expect_error(
    .ame_re_resolve(zi, "marginal"),
    "It needs a fit with no zero-inflation, hurdle, truncated or ordered family",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(zi, show_columns = c("b", "ame"), ame_re = "marginal"),
    class = "spicy_invalid_input"
  )
  # A zi part with random effects only, a hurdle and a truncated family
  # are conditional too.
  others <- list(
    zi_random = glmmTMB::glmmTMB(
      TICKS ~ YEAR + (1 | BROOD),
      ziformula = ~ 0 + (1 | LOCATION),
      family = poisson,
      data = d
    ),
    hurdle = glmmTMB::glmmTMB(
      TICKS ~ YEAR + (1 | BROOD),
      ziformula = ~1,
      family = glmmTMB::truncated_poisson,
      data = d
    ),
    truncated = glmmTMB::glmmTMB(
      TICKS ~ YEAR + (1 | BROOD),
      family = glmmTMB::truncated_poisson,
      data = d[d$TICKS > 0, ]
    )
  )
  for (nm in names(others)) {
    expect_identical(
      .ame_re_resolve(others[[nm]], NULL),
      "conditional",
      info = nm
    )
  }
  expect_identical(
    .ame_re_resolve(stats::lm(mpg ~ wt, mtcars), "zero"),
    NA_character_
  )
  expect_error(
    table_regression(stats::lm(mpg ~ wt, mtcars), ame_re = "every"),
    class = "spicy_invalid_input"
  )
})

test_that("`ame_re` is ignored without an AME column or a mixed model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- stats::glm(am ~ wt, binomial, mtcars)
  expect_warning(
    table_regression(m, show_columns = c("b", "ame"), ame_re = "zero"),
    "no model has random effects",
    class = "spicy_ignored_arg"
  )
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject), lme4::sleepstudy)
  expect_warning(
    table_regression(fit, ame_re = "zero"),
    "no AME column",
    class = "spicy_ignored_arg"
  )
  # An ignored value is dropped: one this class cannot take does not
  # stop the table afterwards.
  skip_if_not_installed("glmmTMB")
  zi <- glmmTMB::glmmTMB(
    TICKS ~ YEAR + (1 | BROOD),
    ziformula = ~1,
    family = poisson,
    data = lme4::grouseticks
  )
  expect_warning(
    table_regression(zi, ame_re = "marginal"),
    "no AME column",
    class = "spicy_ignored_arg"
  )
})

test_that("a dispersion formula adds no AME row", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(3)
  G <- 30
  d <- data.frame(
    g = factor(rep(seq_len(G), each = 20)),
    x = rnorm(G * 20),
    w = rnorm(G * 20)
  )
  d$y <- rpois(nrow(d), exp(0.3 + 0.2 * d$x + rnorm(G, 0, 0.5)[d$g]))
  fit <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ x + (1 | g),
    dispformula = ~w,
    family = glmmTMB::nbinom2,
    data = d
  ))
  expect_identical(rownames(ar_rows(fit)), "x")
  expect_identical(rownames(ar_rows(fit, ame_re = "conditional")), "x")
})

test_that("the robust fallback takes the joint matrix of the model", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  fit <- glmmTMB::glmmTMB(
    TICKS ~ YEAR + (1 | BROOD),
    family = poisson,
    data = lme4::grouseticks
  )
  ref <- .compute_ame_rows_for_frame(fit, ci_level = 0.95)
  V <- stats::vcov(fit, full = TRUE) * 4
  # The first attempt, with the robust matrix, fails; the second must
  # not carry it.
  calls <- 0L
  real <- .ame_re_call
  local_mocked_bindings(.ame_re_call = function(
    fit,
    ame_re,
    ame_type,
    p,
    newdata,
    args
  ) {
    calls <<- calls + 1L
    if (calls == 1L) {
      stop("synthetic failure")
    }
    real(fit, ame_re, ame_type, p, newdata, args)
  })
  expect_warning(
    got <- .compute_ame_rows_for_frame(fit, ci_level = 0.95, vc = V),
    "falls back",
    class = "spicy_fallback"
  )
  expect_identical(calls, 2L)
  expect_equal(got, ref)
})

test_that("the design of the random effects is checked against the fit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  fit <- lme4::glmer(yl ~ x + (1 + x | g), family = binomial, data = d)
  expect_length(.ame_re_parts(fit)$terms, 1L)
  # A term that does not match the design of the fit is refused.
  p <- .ame_re_parts_lme4(fit)
  mf <- stats::model.frame(fit)
  p$bars <- list(quote(1 | h))
  expect_error(
    .ame_re_design(p, mf, fit),
    "does not match",
    class = "spicy_invalid_input"
  )
  # A transformation by the whole data, without `predvars`, is refused
  # with the third remedy.
  f2 <- lme4::glmer(
    yl ~ x + (1 + I(x - mean(x)) | g),
    family = binomial,
    data = d
  )
  expect_error(
    .ame_re_parts(f2),
    "compute the variable in the data",
    class = "spicy_invalid_input"
  )
  # Gauss-Hermite weights sum to one and integrate x^2 and x^4 exactly.
  q <- .ame_re_rule(20L)
  expect_equal(sum(q$weights), 1)
  expect_equal(sum(q$weights * q$nodes^2), 1)
  expect_equal(sum(q$weights * q$nodes^4), 3)
  # Covariance blocks that do not move with theta are refused.
  real <- .ame_re_parts_lme4
  local_mocked_bindings(.ame_re_parts_lme4 = function(fit) {
    p <- real(fit)
    D0 <- p$D(p$theta)
    p$D <- function(th) D0
    p
  })
  expect_error(
    .ame_re_parts(fit),
    "does not move",
    class = "spicy_invalid_input"
  )
})

test_that("data-dependent bases in the random part take their fitted form", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(7)
  G <- 30
  d <- data.frame(
    g = factor(rep(seq_len(G), each = 20)),
    x = rnorm(G * 20, 3, 2)
  )
  d$yb <- rbinom(
    nrow(d),
    1,
    stats::plogis(
      -0.5 + 0.3 * d$x + rnorm(G)[d$g] + rnorm(G, 0, 0.3)[d$g] * (d$x - 3)
    )
  )
  # The oracle: the mean marginal prediction by integrate(), on the
  # design of the fit, differentiated by central difference.
  oracle <- function(b, D, zfun) {
    mp <- function(x) {
      mean(vapply(
        x,
        function(xi) {
          z <- zfun(xi)
          s <- sqrt(drop(t(z) %*% D %*% z))
          stats::integrate(
            function(v) {
              stats::plogis(b[1] + b[2] * xi + s * v) * stats::dnorm(v)
            },
            -Inf,
            Inf,
            rel.tol = 1e-12
          )$value
        },
        numeric(1)
      ))
    }
    (mp(d$x + 1e-4) - mp(d$x - 1e-4)) / 2e-4
  }
  P <- stats::poly(d$x, 2)
  N <- splines::ns(d$x, 3)
  ns <- splines::ns
  bases <- list(
    scale = list(
      quote(1 + scale(x)),
      function(xi) c(1, (xi - mean(d$x)) / stats::sd(d$x))
    ),
    poly = list(
      quote(0 + poly(x, 2)),
      function(xi) drop(stats::predict(P, xi))
    ),
    ns = list(
      # glmmTMB 1.1.15 fails on `splines::ns()` in a bar: `ns` is bound
      # here, in the environment of the formula, which the AME must use.
      quote(0 + ns(x, 3)),
      # predict() of an ns basis needs two points.
      function(xi) stats::predict(N, c(xi, xi))[1L, ]
    )
  )
  for (nm in names(bases)) {
    f <- stats::as.formula(bquote(yb ~ x + (.(bases[[nm]][[1L]]) | g)))
    fits <- list(
      glmer = suppressWarnings(lme4::glmer(f, family = binomial, data = d)),
      glmmTMB = suppressWarnings(glmmTMB::glmmTMB(
        f,
        family = binomial,
        data = d
      ))
    )
    for (k in names(fits)) {
      fit <- fits[[k]]
      if (k == "glmer") {
        b <- lme4::fixef(fit)
        D <- unname(as.matrix(lme4::VarCorr(fit)$g))
      } else {
        b <- glmmTMB::fixef(fit)$cond
        D <- unname(as.matrix(glmmTMB::VarCorr(fit)$cond$g))
        # Over-parametrized here (ns() with three columns), the fit has
        # no positive-definite Hessian: refused.
        if (isFALSE(fit$sdr$pdHess)) {
          expect_error(ar_rows(fit), "not positive definite", info = nm)
          next
        }
      }
      expect_equal(
        ar_rows(fit)["x", "estimate"],
        oracle(b, D, bases[[nm]][[2L]]),
        tolerance = 1e-6,
        info = paste(nm, k)
      )
    }
  }
  # scale(x) in both parts computes by default.
  f3 <- lme4::glmer(
    yb ~ scale(x) + (1 + scale(x) | g),
    family = binomial,
    data = d
  )
  expect_true(is.finite(ar_rows(f3)[1L, "estimate"]))
})

test_that("the nodes are doubled until the integrals settle, with a warning at the cap", {
  skip_on_cran()
  eta <- seq(-4, 4, by = 1)
  sd <- rep(5, length(eta))
  fk <- structure(list(), class = "glmerMod")
  r <- .ame_re_nodes(eta, sd, stats::plogis, stats::dlogis, fk)
  expect_identical(r$n, 400L)
  expect_lte(r$error, 1e-6)
  ref <- vapply(
    eta,
    function(e) {
      stats::integrate(
        function(v) stats::dlogis(e + 5 * v) * stats::dnorm(v),
        -Inf,
        Inf,
        rel.tol = 1e-10
      )$value
    },
    numeric(1)
  )
  got <- .ame_re_gh(stats::dlogis, eta, sd, .ame_re_rule(r$n))
  expect_lt(max(abs(got - ref) / ref), 1e-6)
  # A small SD keeps the first number.
  expect_identical(
    .ame_re_nodes(eta, rep(1, length(eta)), stats::plogis, stats::dlogis, fk)$n,
    100L
  )
  # The cap lowered to 200: an SD of 8 is not reached, and says so, in
  # the name of the class.
  local_mocked_bindings(.ame_re_node_cap = function() 200L)
  expect_warning(
    r8 <- .ame_re_nodes(
      eta,
      rep(8, length(eta)),
      stats::plogis,
      stats::dlogis,
      fk
    ),
    "this `glmerMod` fit rests on averages of the predictions",
    class = "spicy_ame_re_precision"
  )
  expect_identical(r8$n, 200L)
  expect_gt(r8$error, 1e-4)
  # Short of the tolerance but within .AME_RE_WARN: no warning. The
  # error is the move of the two means, the AME's own averages.
  expect_no_warning(
    r5 <- .ame_re_nodes(eta, sd, stats::plogis, stats::dlogis, fk)
  )
  expect_identical(r5$n, 200L)
  expect_gt(r5$error, 1e-6)
  expect_lte(r5$error, 1e-4)
  q <- .ame_re_rule(100L)
  q2 <- .ame_re_rule(200L)
  means <- function(q) {
    c(
      mean(.ame_re_gh(stats::plogis, eta, sd, q)),
      mean(.ame_re_gh(stats::dlogis, eta, sd, q))
    )
  }
  expect_equal(r5$error, max(abs(means(q) - means(q2)) / abs(means(q2))))
  # Nodes of weight zero are left out of the rule.
  expect_true(all(.ame_re_rule(1600L)$weights > 0))
  # A quadrature that overflows is refused, with the SD that causes it.
  expect_error(
    .ame_re_nodes(eta, rep(50, length(eta)), exp, exp, fk),
    "SD up to 50",
    class = "spicy_invalid_input"
  )
})

test_that("lme4: D(theta) follows theta, with or without stored structures", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- ar_sim()
  fit <- lme4::glmer(yl ~ x + (1 + x | g), family = binomial, data = d)
  p <- .ame_re_parts(fit)
  th <- unname(p$theta) + c(0.1, -0.05, 0.08)
  # theta is the lower Cholesky factor, by column.
  L <- matrix(c(th[1], th[2], 0, th[3]), 2)
  expect_equal(matrix(p$D(th)[[1]], 2), L %*% t(L))
  # Without the structures lme4 >= 2.0 stores, VarCorr() reads theta.
  bare <- fit
  attr(bare, "reCovs") <- NULL
  expect_equal(.ame_re_parts(bare)$D(th), p$D(th))
})

test_that("glmmTMB: every covariance structure is computed right or refused", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(3)
  G <- 20
  nt <- 4
  d <- data.frame(
    g = factor(rep(seq_len(G), each = nt * 3)),
    t = rep(rep(seq_len(nt), each = 3), G),
    x = rnorm(G * nt * 3)
  )
  d$tf <- factor(d$t)
  d$pos <- glmmTMB::numFactor(d$t)
  d$y <- rbinom(
    nrow(d),
    1,
    stats::plogis(
      0.2 +
        0.7 * d$x +
        rnorm(G)[d$g] +
        rnorm(G * nt, 0, 0.5)[(as.integer(d$g) - 1L) * nt + d$t]
    )
  )
  M <- diag(nt) * 0.5 + 0.5
  dimnames(M) <- list(levels(d$tf), levels(d$tf))
  forms <- list(
    us = y ~ x + us(1 + x | g),
    diag = y ~ x + diag(1 + x | g),
    cs = y ~ x + cs(0 + tf | g),
    ar1 = y ~ x + ar1(0 + tf | g),
    ou = y ~ x + ou(0 + pos | g),
    exp = y ~ x + exp(0 + pos | g),
    mat = y ~ x + mat(0 + pos | g),
    gau = y ~ x + gau(0 + pos | g),
    toep = y ~ x + toep(0 + tf | g),
    rr = y ~ x + rr(0 + tf | g, d = 1),
    homdiag = y ~ x + homdiag(0 + tf | g),
    propto = y ~ x + propto(0 + tf | g, M),
    equalto = y ~ x + equalto(0 + tf | g, M)
  )
  seen <- character(0)
  for (nm in names(forms)) {
    fit <- tryCatch(
      suppressWarnings(glmmTMB::glmmTMB(
        forms[[nm]],
        family = binomial,
        data = d
      )),
      error = function(e) NULL
    )
    if (is.null(fit)) {
      next
    }
    p <- tryCatch(.ame_re_parts(fit), spicy_invalid_input = function(e) e)
    if (inherits(p, "spicy_invalid_input")) {
      seen <- c(seen, paste(nm, "refused"))
      next
    }
    # The variance of z'b from the design of the fit itself: its Z (one
    # column per level and column of the term) and D repeated by level.
    D <- p$D(p$theta)[[1L]]
    expect_equal(
      unname(D),
      unname(matrix(glmmTMB::VarCorr(fit)$cond[[1L]], nrow(D))),
      info = nm
    )
    Z <- as.matrix(fit$obj$env$data$Z)
    S <- kronecker(diag(nlevels(d$g)), D)
    expect_equal(
      .ame_re_tau2(p, list(D), stats::model.frame(fit)),
      rowSums((Z %*% S) * Z),
      info = nm
    )
    # One parameter multiplies the matrix of propto(), that of equalto() is
    # known.
    if (nm == "propto") {
      expect_equal(unname(D / D[1L]), unname(M))
      expect_length(p$theta, 1L)
      moved <- p$D(p$theta + 0.1)[[1L]]
      expect_gt(moved[1L], D[1L] * 1.05)
      expect_equal(unname(moved / moved[1L]), unname(M))
    } else if (nm == "equalto") {
      expect_length(p$theta, 0L)
      expect_equal(unname(D), unname(M))
    }
    seen <- c(seen, paste(nm, "computed"))
  }
  # The structures checked against the oracle, and the refusal (`mat`, when
  # its fit converges here).
  computed <- c(
    "us",
    "diag",
    "cs",
    "ar1",
    "ou",
    "exp",
    "gau",
    "toep",
    "rr",
    "homdiag",
    "propto",
    "equalto"
  )
  expect_identical(
    sort(sub(" computed$", "", grep("computed$", seen, value = TRUE))),
    sort(computed)
  )
  expect_false("mat computed" %in% seen)
})

test_that("glmmTMB nbinom2: the joint matrix is taken by name, dispersion left out", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  fit <- glmmTMB::glmmTMB(
    TICKS ~ YEAR + HEIGHT + (1 | BROOD),
    family = glmmTMB::nbinom2,
    data = lme4::grouseticks
  )
  V <- stats::vcov(fit, full = TRUE)
  expect_true("disp~(Intercept)" %in% colnames(V))
  keep <- c(names(glmmTMB::fixef(fit)$cond), "theta_1|BROOD.1")
  p <- .ame_re_parts(fit)
  expect_equal(unname(p$V), unname(V[keep, keep]))
  expect_identical(dimnames(p$V)[[1L]], c(keep[1:4], ".theta1"))
})

test_that("the option of marginaleffects is extended and restored, even on error", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  fit <- lme4::glmer(yl ~ x + (1 | g), family = binomial, data = d)
  withr::local_options(marginaleffects_model_classes = "user_class")
  seen <- NULL
  local_mocked_bindings(.spicy_avg_ame = function(...) {
    seen <<- getOption("marginaleffects_model_classes")
    stop("synthetic failure")
  })
  p <- .ame_re_parts(fit)
  expect_error(
    .ame_re_call(fit, "marginal", "slope", p, stats::model.frame(fit), list()),
    "synthetic failure"
  )
  expect_identical(seen, c("user_class", "spicy_ame_re"))
  expect_identical(getOption("marginaleffects_model_classes"), "user_class")
})

test_that("frequency weights and an offset", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  set.seed(4)
  G <- 25
  d <- data.frame(
    g = factor(rep(seq_len(G), each = 8)),
    x = round(rnorm(G * 8), 1),
    expo = runif(G * 8, 1, 5)
  )
  d$y <- rpois(nrow(d), d$expo * exp(0.2 + 0.5 * d$x + rnorm(G, 0, 0.7)[d$g]))
  # An offset in the formula: the closed form of the log link with it.
  fo <- lme4::glmer(
    y ~ x + offset(log(expo)) + (1 | g),
    family = poisson,
    data = d
  )
  b <- lme4::fixef(fo)
  s2 <- lme4::getME(fo, "theta")^2
  expect_equal(
    ar_rows(fo)["x", "estimate"],
    mean(b[["x"]] * d$expo * exp(b[[1]] + b[[2]] * d$x + s2 / 2)),
    tolerance = 1e-8
  )
  # Frequency weights: the AME of the data aggregated with weights is the
  # AME of the data row by row.
  d$yb <- rbinom(nrow(d), 1, stats::plogis(0.3 + d$x + rnorm(G)[d$g]))
  d$xb <- as.integer(d$x > 0)
  ag <- stats::aggregate(list(w = rep(1, nrow(d))), d[c("g", "xb", "yb")], sum)
  fw <- lme4::glmer(
    yb ~ xb + (1 | g),
    family = binomial,
    weights = w,
    data = ag
  )
  fe <- lme4::glmer(yb ~ xb + (1 | g), family = binomial, data = d)
  expect_equal(
    ar_rows(fw)["xb", "estimate"],
    ar_rows(fe)["xb", "estimate"],
    tolerance = 1e-5
  )
})

# The AME of `fit` under `re`, through the frame builder.
ar_frame <- function(fit, re) {
  old <- .ame_state$re
  .ame_state$re <- re
  on.exit(.ame_state$re <- old)
  r <- suppressWarnings(suppressMessages(.compute_ame_rows_for_frame(
    fit,
    ci_level = 0.95
  )))
  r[r$estimate_type == "ame" & !is.na(r$estimate), ]
}

test_that("singular fits: a null variance gives the AME at zero", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  # A random intercept estimated at zero (theta = 0): the gradient in
  # theta vanishes, the marginal AME and its SE are those at zero.
  set.seed(3)
  d <- data.frame(g = factor(rep(1:20, each = 15)), x = rnorm(300))
  d$y <- rbinom(300, 1, stats::plogis(0.2 + 0.8 * d$x))
  fa <- suppressMessages(lme4::glmer(
    y ~ x + (1 | g),
    family = binomial,
    data = d
  ))
  expect_identical(unname(lme4::getME(fa, "theta")), 0)
  m <- ar_frame(fa, "marginal")
  z <- ar_frame(fa, "zero")
  expect_equal(m$estimate, z$estimate, tolerance = 1e-8)
  expect_equal(m$std_error, z$std_error, tolerance = 1e-4)
  # A random slope with a correlation of -1: computed, finite.
  set.seed(6)
  d2 <- data.frame(g = factor(rep(1:25, each = 12)), x = rnorm(300))
  d2$y <- rbinom(300, 1, stats::plogis(0.2 + 0.8 * d2$x + rnorm(25)[d2$g]))
  fb <- suppressMessages(lme4::glmer(
    y ~ x + (1 + x | g),
    family = binomial,
    data = d2
  ))
  expect_true(lme4::isSingular(fb))
  expect_true(all(is.finite(unlist(ar_frame(fb, "marginal")[c(
    "estimate",
    "std_error"
  )]))))
  # A glmmTMB variance collapsed towards zero (SD ~ 1e-4).
  set.seed(11)
  d3 <- data.frame(x = rnorm(300), g = factor(rep(1:25, each = 12)))
  set.seed(11)
  d3$y <- rbinom(300, 1, stats::plogis(0.2 + 0.8 * d3$x))
  fc <- glmmTMB::glmmTMB(y ~ x + (1 | g), family = binomial, data = d3)
  m <- ar_frame(fc, "marginal")
  z <- ar_frame(fc, "zero")
  expect_equal(m$estimate, z$estimate, tolerance = 1e-6)
  expect_equal(m$std_error, z$std_error, tolerance = 1e-2)
  # A singular Hessian, a glmmTMB fit without a positive-definite one.
  local({
    local_mocked_bindings(.ame_re_lme4_hessian = function(fit, par) {
      matrix(1, length(par), length(par))
    })
    expect_error(
      .ame_re_parts(fa),
      "not positive definite",
      class = "spicy_invalid_input"
    )
  })
  real <- .ame_re_parts_tmb
  local_mocked_bindings(.ame_re_parts_tmb = function(fit, vc = NULL) {
    p <- real(fit, vc)
    p$V[] <- NA_real_
    p
  })
  expect_error(
    .ame_re_parts(fc),
    "not positive definite",
    class = "spicy_invalid_input"
  )
})

test_that("the mean must be the inverse link of the linear predictor", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  set.seed(5)
  G <- 30
  n <- 600
  D <- data.frame(
    g = factor(rep(1:G, each = 20)),
    x = rnorm(n),
    t = runif(n, 1, 4)
  )
  u <- rnorm(G, 0, 0.5)[D$g]
  D$n <- sample(5:15, n, TRUE)
  D$k <- rbinom(n, D$n, stats::plogis(0.3 * D$x + u))
  D$p <- D$k / D$n
  D$c <- rpois(n, D$t * exp(0.2 + 0.3 * D$x + u))
  D$nb <- rnbinom(n, mu = exp(1 + 0.3 * D$x + u), size = 2)
  D$ga <- rgamma(n, 2, rate = 2 / exp(0.5 + 0.3 * D$x + u))
  D$b <- stats::plogis(rnorm(n, 0.3 * D$x + u, 0.5))
  D$tw <- D$ga * rbinom(n, 1, 0.8)
  D$ct <- pmax(D$c, 1)
  fits <- list(
    cbind = lme4::glmer(
      cbind(k, n - k) ~ x + (1 | g),
      family = binomial,
      data = D
    ),
    weights = lme4::glmer(
      p ~ x + (1 | g),
      family = binomial,
      data = D,
      weights = n
    ),
    offset = lme4::glmer(
      c ~ x + offset(log(t)) + (1 | g),
      family = poisson,
      data = D
    ),
    nbinom2 = glmmTMB::glmmTMB(
      nb ~ x + (1 | g),
      family = glmmTMB::nbinom2,
      data = D
    ),
    gamma = glmmTMB::glmmTMB(
      ga ~ x + (1 | g),
      family = stats::Gamma("log"),
      data = D
    ),
    beta = glmmTMB::glmmTMB(
      b ~ x + (1 | g),
      family = glmmTMB::beta_family(),
      data = D
    ),
    tweedie = suppressWarnings(glmmTMB::glmmTMB(
      tw ~ x + (1 | g),
      family = glmmTMB::tweedie(),
      data = D
    ))
  )
  for (nm in names(fits)) {
    expect_true(is.list(.ame_re_parts(fits[[nm]])), info = nm)
  }
  # A truncated family, were the registry to let it through.
  tr <- glmmTMB::glmmTMB(
    ct ~ x + (1 | g),
    family = glmmTMB::truncated_poisson(),
    data = D
  )
  expect_error(
    .ame_re_parts(tr),
    "not the inverse link",
    class = "spicy_invalid_input"
  )
})

test_that("offsets: in the formula, or given as an argument", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(5)
  G <- 30
  D <- data.frame(
    g = factor(rep(1:G, each = 20)),
    x = rnorm(G * 20),
    t = runif(G * 20, 1, 4)
  )
  D$c <- rnbinom(
    nrow(D),
    mu = D$t * exp(0.2 + 0.3 * D$x + rnorm(G, 0, 0.5)[D$g]),
    size = 3
  )
  # glmmTMB nbinom2: exp(eta + offset + tau^2 / 2), differentiated in x.
  ft <- glmmTMB::glmmTMB(
    c ~ x + offset(log(t)) + (1 | g),
    family = glmmTMB::nbinom2,
    data = D
  )
  b <- glmmTMB::fixef(ft)$cond
  s2 <- glmmTMB::VarCorr(ft)$cond$g[1L]
  closed <- mean(b[[2]] * D$t * exp(b[[1]] + b[[2]] * D$x + s2 / 2))
  expect_equal(ar_frame(ft, "marginal")$estimate, closed, tolerance = 1e-8)
  # The same offset as an argument: the same AME.
  ft2 <- glmmTMB::glmmTMB(
    c ~ x + (1 | g),
    family = glmmTMB::nbinom2,
    data = D,
    offset = log(t)
  )
  expect_equal(ar_frame(ft2, "marginal")$estimate, closed, tolerance = 1e-6)
  # glmer with `offset =`: its predictions on the data do not carry it,
  # the AME is refused by the prediction check.
  fo <- lme4::glmer(
    c ~ x + (1 | g),
    family = poisson,
    data = D,
    offset = log(t)
  )
  old <- .ame_state$re
  .ame_state$re <- "marginal"
  on.exit(.ame_state$re <- old)
  expect_warning(
    r <- .compute_ame_rows_for_frame(fo, ci_level = 0.95),
    "given as the `offset` argument",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_null(r)
})

test_that("cbind() binomial: the marginal AME is weighted by the trials", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  set.seed(8)
  G <- 20
  d <- data.frame(g = factor(rep(seq_len(G), each = 6)), x = rnorm(G * 6))
  d$size <- sample(2:9, nrow(d), TRUE)
  d$s <- rbinom(nrow(d), d$size, stats::plogis(0.2 + 0.6 * d$x + rnorm(G)[d$g]))
  # The same data, one row per trial.
  long <- d[rep(seq_len(nrow(d)), d$size), c("g", "x")]
  long$y <- unlist(lapply(seq_len(nrow(d)), function(i) {
    rep(c(1, 0), c(d$s[i], d$size[i] - d$s[i]))
  }))
  fits <- list(
    glmer = list(
      lme4::glmer(
        cbind(s, size - s) ~ x + (1 | g),
        family = binomial,
        data = d
      ),
      lme4::glmer(y ~ x + (1 | g), family = binomial, data = long)
    ),
    glmmTMB = list(
      glmmTMB::glmmTMB(
        cbind(s, size - s) ~ x + (1 | g),
        family = binomial,
        data = d
      ),
      glmmTMB::glmmTMB(y ~ x + (1 | g), family = binomial, data = long)
    )
  )
  for (k in names(fits)) {
    expect_equal(
      ar_rows(fits[[k]][[1L]])["x", "estimate"],
      ar_rows(fits[[k]][[2L]])["x", "estimate"],
      tolerance = 1e-5,
      info = k
    )
  }
})

test_that("stacked panels take `ame_re` model by model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  m1 <- lme4::glmer(yl ~ x + (1 | g), family = binomial, data = d)
  m2 <- stats::glm(yl ~ x, family = binomial, data = d)
  st <- suppressWarnings(table_regression(
    list(m1, m2),
    layout = "stacked",
    show_columns = c("b", "ame"),
    ame_re = "conditional",
    output = "long"
  ))
  side <- table_regression(
    m1,
    show_columns = c("b", "ame"),
    ame_re = "conditional",
    output = "long"
  )
  a <- st$estimate[
    st$estimate_type == "ame" &
      st$model_id == st$model_id[1L] &
      !is.na(st$estimate)
  ]
  expect_gt(length(a), 0L)
  expect_equal(
    a,
    side$estimate[side$estimate_type == "ame" & !is.na(side$estimate)]
  )
  # The marginal AME of the same panel differs from the conditional one.
  st0 <- suppressWarnings(table_regression(
    list(m1, m2),
    layout = "stacked",
    show_columns = c("b", "ame"),
    output = "long"
  ))
  a0 <- st0$estimate[
    st0$estimate_type == "ame" &
      st0$model_id == st0$model_id[1L] &
      !is.na(st0$estimate)
  ]
  expect_length(a0, length(a))
  expect_false(isTRUE(all.equal(a0, a)))
})

test_that("na.exclude: the marginal AME of the rows fitted, as under na.omit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("marginaleffects")
  d <- ar_sim()
  d$x[c(3, 40, 41, 200)] <- NA
  fits <- list(
    glmer = function(na) {
      lme4::glmer(
        yl ~ x + f + (1 | g),
        family = binomial,
        data = d,
        na.action = na
      )
    },
    glmmTMB = function(na) {
      glmmTMB::glmmTMB(
        yl ~ x + f + (1 | g),
        family = binomial,
        data = d,
        na.action = na
      )
    }
  )
  for (k in names(fits)) {
    ex <- ar_rows(fits[[k]](stats::na.exclude))
    om <- ar_rows(fits[[k]](stats::na.omit))
    expect_gt(nrow(om), 0L)
    expect_equal(
      ex[, c("estimate", "std.error")],
      om[, c("estimate", "std.error")],
      tolerance = 1e-10,
      info = k
    )
  }
  # Predictions that still do not match the model frame are refused.
  fit <- lme4::glmer(
    yl ~ x + (1 | g),
    family = binomial,
    data = d,
    na.action = stats::na.exclude
  )
  local_mocked_bindings(predict = function(object, ...) 1:3, .package = "stats")
  expect_error(
    .ame_re_parts(fit),
    "do not match the rows",
    class = "spicy_invalid_input"
  )
})

test_that("a constant of the formula leaves the AME of a mixed model as they are", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("lme4")
  m <- 2
  d <- data.frame(x = 2 + sin(1:240), z = cos((1:240) * 1.7), id = gl(12, 20))
  d$y <- d$x + d$z + sin((1:240) * 2.3) + cos(as.integer(d$id))
  d$b <- as.integer(d$y + 2 * sin((1:240) * 3.1) > 2)
  d$s <- d$y + d$x * sin(2 * as.integer(d$id))
  fits <- list(
    list(
      glmmTMB::glmmTMB(b ~ I(x - m) + z + (1 | id), d, family = binomial),
      glmmTMB::glmmTMB(b ~ I(x - 2) + z + (1 | id), d, family = binomial)
    ),
    list(
      glmmTMB::glmmTMB(y ~ I(x - m) + z + (1 | id), d),
      glmmTMB::glmmTMB(y ~ I(x - 2) + z + (1 | id), d)
    ),
    # In a random slope only.
    list(
      glmmTMB::glmmTMB(s ~ x + z + (I(x - m) | id), d),
      glmmTMB::glmmTMB(s ~ x + z + (I(x - 2) | id), d)
    ),
    list(
      lme4::glmer(b ~ I(x - m) + z + (1 | id), d, family = binomial),
      lme4::glmer(b ~ I(x - 2) + z + (1 | id), d, family = binomial)
    )
  )
  run <- function(fit, ...) {
    out <- table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long",
      ...
    )
    out <- out[out$estimate_type %in% "ame", ]
    out[order(out$estimate), c("estimate", "std.error")]
  }
  for (p in fits) {
    for (re in c("marginal", "zero", "conditional")) {
      for (type in c("slope", "sd")) {
        expect_no_warning(got <- run(p[[1L]], ame_re = re, ame_type = type))
        expect_equal(nrow(got), 2L)
        expect_equal(
          got,
          run(p[[2L]], ame_re = re, ame_type = type),
          tolerance = 1e-7,
          ignore_attr = TRUE
        )
      }
    }
  }
})
