# The step of the average slope of a transformed predictor (.ame_step_for(),
# R/regression_ame_step.R). marginaleffects takes 1e-4 times the range of the
# predictor for every row: a row without a prediction on both sides left the
# average without a word, and `log(x)` over several orders of magnitude had
# another slope. The exact values are the averages of the analytic
# derivatives, never those of marginaleffects.

slope_data <- function(n = 300L, seed = 77L) {
  set.seed(seed)
  spread <- function(from, to) exp(stats::runif(n, log(from), log(to)))
  d <- data.frame(
    x = c(rep(0, 60), stats::runif(n - 60, 0.2, 4)),
    z = stats::rnorm(n),
    inc = spread(10, 5e5),
    inc30 = spread(30, 5e5),
    inc1k = spread(1000, 1e5),
    emp = pmax(1, round(spread(1, 5e4))),
    tiny = c(1e-6, 1e-5, 1e-4, stats::runif(n - 3, 0.2, 4)),
    pos = c(1e-5, stats::runif(n - 1, 0.2, 4)),
    conc = spread(1e-9, 1e-5),
    age = stats::runif(n, 20, 80),
    p = stats::runif(n, 0.02, 0.98),
    big = 1e6 + 3e5 * stats::rnorm(n),
    w = stats::runif(n, 0.5, 2),
    g = factor(rep(1:30, length.out = n))
  )
  d$k <- stats::rpois(n, 1.5)
  lp <- 0.4 * d$z + stats::rnorm(n)
  d$y <- 1 + 0.7 * sqrt(d$x) + lp
  d$yi <- 2 + 0.5 * log(d$inc) + lp
  d$yb <- stats::rbinom(n, 1, stats::plogis(-2 + 0.25 * log(d$inc)))
  d$cnt <- stats::rnbinom(n, mu = exp(0.3 + 0.1 * log(d$inc)), size = 2)
  d$yo <- cut(
    0.3 * log(d$inc) + 0.4 * d$z + stats::rlogis(n),
    c(-Inf, 2, 4, Inf),
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d$wave <- stats::ave(seq_len(n), d$g, FUN = seq_along)
  d$yg <- d$yi + stats::rnorm(30)[d$g]
  d$time <- exp(0.2 * log(d$inc) + lp / 2)
  d$event <- rep(c(1, 1, 1, 0), length.out = n)
  d
}

# Years since 2007, `year`, and outcomes that bend with them.
year_data <- function() {
  d <- slope_data()
  n <- nrow(d)
  d$year <- (8 * seq_len(n)) %% 35 - 17
  lp <- -2 + 0.25 * log(d$inc) + 0.04 * d$year - 2e-3 * d$year^2
  d$share <- stats::plogis(lp + stats::qlogis(d$p) / 2)
  d$hit <- stats::rbinom(n, 1, stats::plogis(lp))
  d$pop <- exp(stats::runif(n, 2, 5))
  d$cases <- stats::rpois(n, d$pop * exp(lp / 2 - 2))
  d$deg <- sample(c(1, 2, 5), n, TRUE)
  d$own <- stats::rbinom(n, 1, 0.5)
  d$site <- factor(rep(1:5, length.out = n))
  d
}

# The AME and the coefficient rows of the table of `fit`, its note, and the
# warnings of a predictor without an AME (muffled; any other warning leaks).
slope_tab <- function(fit, ...) {
  said <- character()
  tab <- withCallingHandlers(
    table_regression(fit, show_columns = c("b", "ame", "ame_se"), ...),
    spicy_undefined_stat = function(w) {
      said <<- c(said, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  long <- attr(tab, "spicy_long")
  list(
    ame = long[long$estimate_type == "ame", , drop = FALSE],
    b = long[long$estimate_type == "B", , drop = FALSE],
    note = gsub("[\u00a0\n ]+", " ", paste(attr(tab, "note"), collapse = " ")),
    said = said
  )
}

slope_row <- function(res, term) {
  row <- res$ame[sub("^.*: ", "", res$ame$term) == term, , drop = FALSE]
  expect_gt(nrow(row), 0L)
  row
}

expect_exact <- function(fit, term, exact, ..., tol = 1e-6) {
  expect_exact_row(slope_tab(fit, ...), term, exact, tol)
}

expect_exact_row <- function(res, term, exact, tol = 1e-6) {
  row <- slope_row(res, term)
  expect_length(row$estimate, length(exact))
  expect_lt(max(abs(row$estimate / exact - 1)), tol)
  expect_true(all(is.finite(row$se) & row$se > 0))
  expect_identical(res$said, character())
  invisible(row)
}

# A model has the same AME, and the same standard error, on the year as on the
# years since 2007. `fit`: the expression that fits it to `d`.
expect_same_since <- function(fit, d, rows, ...) {
  shown <- function(res) res$ame[!res$ame$is_reference %in% TRUE, ]
  from <- shown(slope_tab(eval(fit), ...))
  expect_identical(nrow(from), rows)
  expect_true(all(from$se > 0))
  d$year <- 2007 + d$year
  ame <- shown(slope_tab(eval(fit), ...))
  expect_identical(ame$term, from$term)
  expect_lt(max(abs(ame$estimate / from$estimate - 1)), 1e-4)
  expect_lt(max(abs(ame$se / from$se - 1)), 1e-3)
  invisible(list(from, ame))
}

expect_emptied <- function(res, term, said, noted) {
  row <- slope_row(res, term)
  expect_true(all(is.na(row$estimate) & is.na(row$se) & is.na(row$p_value)))
  expect_length(res$said, 1L)
  expect_match(res$said, said, fixed = TRUE)
  expect_match(res$note, noted, fixed = TRUE)
}

edge_note <- "values at the edge of the domain of its transformation"
gap_note <- "increase takes some values out of the domain"

test_that("the average slope of a transformed predictor is exact (lm)", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- slope_data()
  cases <- list(
    list(yi ~ log(inc) + z, "log(inc)", 1 / d$inc),
    list(yi ~ log(inc30) + z, "log(inc30)", 1 / d$inc30),
    list(yi ~ log(inc1k) + z, "log(inc1k)", 1 / d$inc1k),
    list(yi ~ log(emp) + z, "log(emp)", 1 / d$emp),
    list(y ~ sqrt(tiny) + z, "sqrt(tiny)", 0.5 / sqrt(d$tiny)),
    list(y ~ I(1 / pos) + z, "I(1/pos)", -1 / d$pos^2),
    list(y ~ log(conc) + z, "log(conc)", 1 / d$conc)
  )
  for (case in cases) {
    fit <- lm(case[[1L]], data = d)
    b <- stats::coef(fit)[[2L]]
    row <- expect_exact(fit, case[[2L]], b * mean(case[[3L]]))
    # The slope is b times a number of the data: so is its standard error.
    se <- sqrt(diag(stats::vcov(fit)))[[2L]] * abs(mean(case[[3L]]))
    expect_equal(row$se, se, tolerance = 1e-3)
    # The closed-form contrast under a cluster-robust matrix.
    cr <- expect_exact(
      fit,
      case[[2L]],
      b * mean(case[[3L]]),
      vcov = "CR2",
      cluster = d$g
    )
    expect_equal(cr$estimate, row$estimate, tolerance = 1e-7)
  }
})

test_that("the average slope is exact on the response scale, weights included", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  d <- slope_data()
  fit <- MASS::glm.nb(cnt ~ log(inc) + z, data = d)
  expect_exact(
    fit,
    "log(inc)",
    mean(stats::fitted(fit) * stats::coef(fit)[[2L]] / d$inc)
  )
  wls <- lm(yi ~ log(inc) + z, data = d, weights = w)
  expect_exact(
    wls,
    "log(inc)",
    stats::coef(wls)[[2L]] * stats::weighted.mean(1 / d$inc, d$w)
  )
  # Per category.
  fit <- MASS::polr(yo ~ log(inc) + z, data = d, Hess = TRUE)
  dens <- sapply(fit$zeta, function(cut) stats::dlogis(cut - fit$lp))
  by_cat <- cbind(-dens[, 1L], dens[, 1L] - dens[, 2L], dens[, 2L])
  expect_exact(
    fit,
    "log(inc)",
    unname(colMeans(by_cat / d$inc)) * stats::coef(fit)[[1L]]
  )
  fit <- nnet::multinom(
    yo ~ log(inc) + z,
    data = d,
    trace = FALSE,
    reltol = 1e-12
  )
  p <- stats::fitted(fit)
  b <- c(0, stats::coef(fit)[, 2L])
  exact <- colMeans(p * (rep(b, each = nrow(p)) - drop(p %*% b)) / d$inc)
  row <- slope_row(slope_tab(fit), "log(inc)")
  expect_setequal(row$outcome_level, names(exact))
  expect_equal(
    row$estimate,
    unname(exact[row$outcome_level]),
    tolerance = 1e-6
  )
})

test_that("the offset of a polr is kept over a step of its own", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  d <- slope_data()
  d$off <- d$z / 2
  fit <- MASS::polr(yo ~ log(inc) + offset(off), data = d, Hess = TRUE)
  b <- stats::coef(fit)[[1L]]
  zeta <- fit$zeta
  lp <- b * log(d$inc) + d$off
  F1 <- sapply(zeta, function(cut) stats::dlogis(cut - lp))
  exact <- b *
    c(
      mean(-F1[, 1L] / d$inc),
      mean((F1[, 1L] - F1[, 2L]) / d$inc),
      mean(F1[, 2L] / d$inc)
    )
  row <- expect_exact(fit, "log(inc)", exact)
  # The delta method by hand for the first category, -b mean(f(z1 - lp) / x).
  u <- stats::plogis(zeta[[1L]] - lp)
  f <- u * (1 - u)
  f1 <- f * (1 - 2 * u)
  J <- c(
    -mean(f / d$inc) + b * mean(f1 * log(d$inc) / d$inc),
    -b * mean(f1 / d$inc),
    0
  )
  se <- sqrt(drop(J %*% stats::vcov(fit) %*% J))
  expect_equal(row$se[1L], se, tolerance = 1e-3)
  # Beside a year, whose coefficient goes with the thresholds.
  d$year <- 1990 + d$age / 2
  fit <- MASS::polr(yo ~ log(inc) + year + offset(off), data = d, Hess = TRUE)
  b <- stats::coef(fit)[[1L]]
  u <- stats::plogis(
    fit$zeta[[1L]] - b * log(d$inc) - stats::coef(fit)[[2L]] * d$year - d$off
  )
  f <- u * (1 - u)
  f1 <- f * (1 - 2 * u)
  J <- b * colMeans(f1 / d$inc * cbind(log(d$inc), d$year, -1, 0))
  J[1L] <- J[1L] - mean(f / d$inc)
  row <- slope_row(slope_tab(fit), "log(inc)")
  expect_equal(row$estimate[1L], -b * mean(f / d$inc), tolerance = 1e-6)
  se <- sqrt(drop(J %*% .fit_vcov(fit) %*% J))
  expect_equal(row$se[1L], se, tolerance = 1e-3)
  # Without a slope, and under "unit".
  zero <- MASS::polr(yo ~ sqrt(k) + offset(off), data = d, Hess = TRUE)
  expect_emptied(
    slope_tab(zero),
    "sqrt(k)",
    "does not exist just beside",
    edge_note
  )
  prop <- MASS::polr(yo ~ qlogis(p) + offset(off), data = d, Hess = TRUE)
  res <- slope_tab(prop, ame_type = "unit")
  expect_emptied(res, "qlogis(p)", "one unit above 300 of its 300", gap_note)
})

test_that("the standard error holds beside a predictor in large units", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("ordinal")
  d <- slope_data()
  # A glm, whose Jacobian is analytic, and a clm, whose is numerical.
  fit <- glm(yb ~ log(inc) + big, family = binomial, data = d)
  p <- stats::fitted(fit)
  v <- p * (1 - p)
  b <- stats::coef(fit)[[2L]]
  J <- colMeans(b * v * (1 - 2 * p) * stats::model.matrix(fit) / d$inc)
  J[2L] <- J[2L] + mean(v / d$inc)
  se <- sqrt(drop(J %*% stats::vcov(fit) %*% J))
  row <- expect_exact(fit, "log(inc)", b * mean(v / d$inc))
  expect_equal(row$se, se, tolerance = 1e-3)

  # clm() warns of the scale of `big`, and its estimates are those of glm().
  d$yb2 <- factor(d$yb)
  fit <- suppressWarnings(ordinal::clm(yb2 ~ log(inc) + big, data = d))
  row <- slope_row(slope_tab(fit), "log(inc)")
  expect_equal(
    abs(row$estimate),
    rep(b * mean(v / d$inc), 2L),
    tolerance = 1e-4
  )
  expect_equal(row$se, rep(se, 2L), tolerance = 1e-3)
})

test_that("the standard error holds beside a coefficient the data do not tell", {
  skip_on_cran()
  # Independent coefficients are their own axes, moved by their standard
  # error, and in proportion to their size without a variance.
  b <- c(2, -11, 1e6, 1e-6, 0.5, 0)
  se <- c(0.1, 3428, 5e4, 1e-7, NA, NA)
  axes <- .ame_axes_of(b, diag(c(se[1:4]^2, 0, NA)))
  moved <- c(0.1, 3428, 5e4, 1e-7, 5e-4, 1e-7)
  expect_equal(rowSums(abs(axes$moves)) / moved, rep(1, 6))
  expect_equal(axes$moves %*% axes$inverse, diag(6L))
  expect_equal(axes$own / se, ifelse(is.na(se), NA, 1))
  expect_equal(axes$held / se, ifelse(is.na(se), NA, 1))
  axes <- .ame_axes_of(c(2, 0), diag(NA_real_, 2L))
  expect_equal(diag(axes$moves) / c(2e-3, 1e-7), c(1, 1))
  expect_equal(axes$moves %*% axes$inverse, diag(2L))

  # The groups differ by less than chance: their variance is 0, and its
  # logarithm anything below -5. The AME and its SE are those of the glm.
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("glmmTMB")
  d <- slope_data()
  d$even <- factor((rank(d$yb, ties.method = "first") - 1) %% 30)
  fit <- suppressWarnings(suppressMessages(glmmTMB::glmmTMB(
    yb ~ log(inc) + (1 | even),
    family = binomial,
    data = d
  )))
  V <- stats::vcov(fit, full = TRUE)
  expect_gt(sqrt(V[nrow(V), nrow(V)]), 100)
  p <- stats::fitted(glm(yb ~ log(inc), family = binomial, data = d))
  v <- p * (1 - p)
  b <- glmmTMB::fixef(fit)$cond[["log(inc)"]]
  J <- colMeans(b * v * (1 - 2 * p) * cbind(1, log(d$inc)) / d$inc)
  J[2L] <- J[2L] + mean(v / d$inc)
  expect_warning(
    row <- expect_exact(fit, "log(inc)", b * mean(v / d$inc), tol = 1e-4),
    "Singular fit"
  )
  expect_equal(
    row$se,
    sqrt(drop(J %*% stats::vcov(fit)$cond %*% J)),
    tolerance = 1e-3
  )
})

# What .ame_along_axes() says of the AME `f()` of independent coefficients at 0,
# of standard errors `se`, and the axes it asked for.
along_axes <- function(f, se) {
  k <- length(se)
  est <- f(numeric(k))
  asked <- list()
  ways <- function(moves) {
    asked <<- c(asked, list(which(rowSums(moves != 0) > 0)))
    way <- function(by) {
      J <- apply(moves, 2L, function(m) (f(by * m) - est) / by)
      matrix(J, nrow = length(est))
    }
    list(up = way(0.03), down = way(-0.021))
  }
  V <- diag(se^2, k)
  grain <- rep(.Machine$double.eps, length(est))
  axes <- .ame_axes_of(numeric(k), V)
  c(.ame_along_axes(axes, est, V, ways, grain), list(asked = asked))
}

test_that("a move along an axis is cut until the AME is straight over it", {
  skip_on_cran()
  # A curve that bends little over 0.03 standard errors: one move.
  found <- along_axes(function(b) stats::plogis(0.4 + b), 0.2)
  slope <- stats::dlogis(0.4)
  expect_length(found$asked, 1L)
  expect_equal(drop(found$J), slope, tolerance = 1e-4)
  expect_equal(found$se, 0.2 * slope, tolerance = 1e-4)
  # A probability of 4e-8 with a standard error of 5000 on the logit scale, in
  # the same AME as an ordinary coefficient, whose axis is moved twice. An AME
  # that does not exist asks for nothing.
  level <- function(b) c(stats::plogis(b[1L] - 17) + b[2L], NA)
  found <- along_axes(level, c(5000, 1e-4))
  slope <- stats::dlogis(17)
  expect_equal(found$J[1L, ] / c(slope, 1), c(1, 1), tolerance = 1e-3)
  expect_equal(
    found$se[1L] / sqrt((5000 * slope)^2 + 1e-8),
    1,
    tolerance = 1e-3
  )
  expect_identical(found$asked[1:2], list(1:2, 1:2))
  expect_identical(unique(found$asked[-(1:2)]), list(1L))
  expect_identical(found$no_se, c(NA, NA))
  expect_identical(is.na(found$se), c(FALSE, TRUE))
  # The first moves take 10 probabilities to 1 one way, and 7 to 0 the other:
  # the two derivatives are the same.
  both <- function(b) 10 * stats::plogis(b - 17) + 7 * stats::plogis(b + 17)
  expect_equal((both(150) - 7) / 0.03, (7 - both(-105)) / 0.021)
  found <- along_axes(both, 5000)
  expect_equal(drop(found$J) / (17 * slope), 1, tolerance = 1e-3)
  # Nor does a model without a variance.
  found <- along_axes(level, c(NA, NA))
  expect_length(found$asked, 1L)
  expect_identical(found$no_se, c(NA, NA))
  expect_true(all(is.na(found$se)))
  # A move may end where the model predicts nothing.
  root <- function(b) if (b < -1) NA_real_ else sqrt(1 + b)
  found <- along_axes(root, 1000)
  expect_equal(drop(found$J), 0.5, tolerance = 1e-3)
})

test_that("a derivative that does not settle gives no standard error", {
  skip_on_cran()
  # A corner, and an AME whose standard error is below its rounding. The other
  # AME keeps its own.
  for (f in list(abs, function(b) 1 + stats::plogis(b / 1e-7 - 35))) {
    found <- along_axes(function(b) c(f(b[1L]) + b[2L], b[2L]), c(1, 1e-10))
    expect_length(found$asked, 1L + .AME_AXIS_CUTS)
    expect_identical(found$no_se, c("unsettled", NA))
    expect_identical(is.na(found$J), matrix(c(TRUE, FALSE), 2L, 2L))
    expect_equal(found$J[2L, ], c(0, 1))
    expect_equal(found$se / 1e-10, c(NA, 1))
  }
})

test_that("the standard error holds beside a level without events", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("MASS")
  # The data say nothing of the level `a`, whose standard error is in the
  # hundreds or the thousands on the logit scale: 0.03 of it takes the
  # probabilities from 0 to 1.
  d <- slope_data()
  d$lev <- factor(rep(c("a", "b", "c"), 100L))
  d$hit <- ifelse(d$lev == "a", 0L, d$yb)
  # The AME of the levels `b` and `c` and of `z`, and their standard errors, by
  # hand: those of a logit of coefficients `b`, of variance `V`.
  by_hand <- function(b, V, off = 0) {
    prob <- function(X) stats::plogis(drop(X %*% b) + off)
    curve <- function(X) prob(X) * (1 - prob(X))
    all_in <- function(lev) cbind(1, lev == "b", lev == "c", d$z)
    X0 <- all_in("a")
    level <- function(X) {
      J <- colMeans(curve(X) * X - curve(X0) * X0)
      c(mean(prob(X) - prob(X0)), sqrt(drop(J %*% V %*% J)))
    }
    X <- all_in(d$lev)
    J <- b[[4L]] * colMeans(curve(X) * (1 - 2 * prob(X)) * X)
    J[4L] <- J[4L] + mean(curve(X))
    slope <- c(b[[4L]] * mean(curve(X)), sqrt(drop(J %*% V %*% J)))
    rbind(level(all_in("b")), level(all_in("c")), slope)
  }
  expect_by_hand <- function(res, exact, group = NULL) {
    ame <- res$ame[!res$ame$is_reference %in% TRUE, ]
    if (!is.null(group)) {
      ame <- ame[ame$outcome_level == group, ]
    }
    expect_identical(sub("^.*: ", "", ame$term), c("levb", "levc", "z"))
    expect_equal(ame$estimate, unname(exact[, 1L]), tolerance = 1e-6)
    expect_lt(max(abs(ame$se / exact[, 2L] - 1)), 1e-3)
    expect_identical(res$said, character())
  }
  fit <- glm(hit ~ lev + z + offset(p), family = binomial, data = d)
  expect_gt(max(.fit_vcov(fit)), 100^2)
  expect_by_hand(slope_tab(fit), by_hand(coef(fit), .fit_vcov(fit), d$p))
  fit <- mgcv::gam(hit ~ lev + z, family = binomial, data = d)
  expect_gt(max(.fit_vcov(fit)), 100^2)
  expect_by_hand(slope_tab(fit), by_hand(coef(fit), .fit_vcov(fit)))
  fit <- glmmTMB::glmmTMB(hit ~ lev + z, family = binomial, data = d)
  expect_gt(max(.fit_vcov(fit)), 100^2)
  exact <- by_hand(glmmTMB::fixef(fit)$cond, .fit_vcov(fit))
  expect_by_hand(slope_tab(fit), exact)
  # An ordinal response held by one category, `hi`, in that level. The logit of
  # the first category is that of its threshold less the other terms.
  d$yo[d$lev == "a"] <- "hi"
  fit <- MASS::polr(yo ~ lev + z + offset(p), data = d, Hess = TRUE)
  turn <- rbind(c(0, 0, 0, 1, 0), -cbind(diag(3L), 0, 0))
  V <- turn %*% .fit_vcov(fit) %*% t(turn)
  expect_gt(max(V), 100^2)
  b <- drop(turn %*% c(coef(fit), fit$zeta))
  expect_by_hand(slope_tab(fit), by_hand(b, V, -d$p), "lo")
})

test_that("an AME whose derivative does not settle has no standard error", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  d <- slope_data()
  d$lev <- factor(rep(c("a", "b", "c"), 100L))
  d$hit <- ifelse(d$lev == "a", 0L, d$yb)
  fits <- list(
    mgcv::gam(hit ~ lev + z, family = binomial, data = d),
    glm(hit ~ lev + z + offset(p), family = binomial, data = d)
  )
  # No move is small enough. One warning names the variables, a factor as one.
  local_mocked_bindings(.AME_AXIS_BEND = -1, .AME_AXIS_CUTS = 0L)
  for (fit in fits) {
    res <- slope_tab(fit)
    ame <- res$ame[!res$ame$is_reference %in% TRUE, ]
    expect_identical(nrow(ame), 3L)
    expect_true(all(is.finite(ame$estimate)))
    expect_true(all(is.na(ame[c("se", "ci_low", "ci_high", "p_value")])))
    expect_length(res$said, 1L)
    expect_match(res$said, "AME of `lev`, `z`: the", fixed = TRUE)
  }
  # The slope of an nls() over a step of its own. That of `z` is left to
  # marginaleffects.
  fit <- nls(yi ~ a + b * log(inc) + e * z, d, list(a = 2, b = 0.5, e = 0))
  res <- slope_tab(fit)
  expect_setequal(res$ame$term, c("inc", "z"))
  expect_true(all(is.finite(res$ame$estimate)))
  expect_identical(is.na(res$ame$se), res$ame$term == "inc")
  expect_length(res$said, 1L)
  expect_match(res$said, "AME of `inc`: the", fixed = TRUE)
})

test_that("a fit almost without residual keeps the standard errors of its AME", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  d <- slope_data()
  d$y <- 2 * d$x + d$p + 1e-10 * d$z
  # 0.03 standard errors are below the rounding of the predictions. The AME of
  # an additive model is its coefficient.
  fit <- glm(y ~ x + age + offset(p), data = d)
  expect_warning(res <- slope_tab(fit), "gaussian / identity glm")
  expect_identical(res$ame$term, c("x", "age"))
  se <- res$b$se[match(res$ame$term, res$b$term)]
  expect_true(all(se > 0 & se < 1e-10))
  expect_equal(res$ame$se / se, c(1, 1), tolerance = 1e-2)
  expect_identical(res$said, character())
  # The rounding is that of the terms, 1e5 times their sum beside a year and
  # its square.
  d$year <- (8 * seq_len(nrow(d))) %% 35 - 17
  bent <- d$age + 0.2 * d$year - 0.01 * d$year^2 + d$p
  d$bent <- bent * (1 + 1e-7 * d$z)
  curve <- quote(glm(
    bent ~ age + year + I(year^2) + offset(p),
    family = Gamma("identity"),
    data = d
  ))
  expect_same_since(curve, d, 2L)
  # Without any, the standard errors are 0, which marginaleffects takes for
  # none.
  fit <- mgcv::gam(y ~ x + age, data = d)
  fit$Vp[] <- 0
  res <- slope_tab(fit)
  expect_identical(res$ame$term, c("x", "age"))
  expect_true(all(res$b$se == 0))
  expect_true(all(res$ame$se == 0 & res$ame$p_value == 0))
  expect_equal(res$ame$ci_high, res$ame$estimate)
  expect_identical(res$said, character())
})

test_that("an AME of negative variance has no standard error, and says so", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  d <- year_data()
  said <- "Negative variance of the AME of %s; SE, CI and p are left empty."
  # Those of the coefficients are negative too, and said.
  fit <- mgcv::gam(hit ~ year + z, family = binomial, data = d)
  fit$Vp <- -fit$Vp
  res <- slope_tab(fit)
  expect_identical(res$ame$term, c("year", "z"))
  expect_true(all(is.finite(res$ame$estimate) & is.na(res$ame$se)))
  expect_length(res$said, 2L)
  about <- grep("of the AME", res$said, fixed = TRUE, value = TRUE)
  expect_length(about, 1L)
  expect_match(about, sprintf(said, "`year`, `z`"), fixed = TRUE)
  # That of one AME alone, differentiated along the axes: the coefficients keep
  # theirs.
  d$year <- 107 + d$year
  fit <- mgcv::gam(hit ~ year + I(year^2) + z, family = binomial, data = d)
  tab <- .spicy_avg_ame(fit, newdata = d)
  J <- attr(tab, "spicy_derivative")[tab$term == "year", ]
  u <- drop(fit$Vp %*% J)
  fit$Vp <- fit$Vp - 2 * tcrossprod(u) / sum(u * J)
  res <- slope_tab(fit)
  expect_true(all(res$b$se > 0))
  expect_identical(res$ame$term, c("year", "z"))
  expect_true(all(is.finite(res$ame$estimate)))
  expect_identical(is.na(res$ame$se), c(TRUE, FALSE))
  expect_length(res$said, 1L)
  expect_match(res$said, sprintf(said, "`year`"), fixed = TRUE)
})

test_that("an AME without a derivative leaves the others theirs", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("rms")
  d <- year_data()
  d$year <- 2007 + d$year
  # The table of `fit` when the AME of row `i` has none.
  along <- .ame_along_axes
  without <- function(i, fit, ...) {
    local_mocked_bindings(.ame_along_axes = function(...) {
      found <- along(...)
      found$J[i, ] <- found$se[i] <- NA
      found$no_se[i] <- "unsettled"
      found
    })
    slope_tab(fit, ...)
  }
  fit <- glm(
    cases ~ site + z + year + I(year^2) + offset(log(pop)),
    family = poisson,
    data = d
  )
  want <- slope_tab(fit, vcov = "CR2", cluster = d$g)
  expect_true(all(want$ame$se[!want$ame$is_reference %in% TRUE] > 0))
  # The first is that of `pop`, of the offset alone: it is not shown.
  res <- without(1L, fit, vcov = "CR2", cluster = d$g)
  expect_equal(res$ame, want$ame)
  expect_identical(res$said, character())
  # The others keep their degrees of freedom too.
  res <- without(2L, fit, vcov = "CR2", cluster = d$g)
  lost <- res$ame$term == "site2"
  expect_identical(sum(lost), 1L)
  expect_identical(is.na(res$ame$se), is.na(want$ame$se) | lost)
  expect_equal(res$ame$estimate, want$ame$estimate)
  expect_equal(res$ame$se[!lost], want$ame$se[!lost])
  expect_equal(res$ame$df[!lost], want$ame$df[!lost])
  expect_length(res$said, 1L)
  expect_match(res$said, "AME of `site`", fixed = TRUE)
  # The AME of a category of an ordinal lrm() is the difference of those of two
  # tails. The first is that of `hi`, on which `mid` rests too.
  fit <- rms::lrm(yo ~ log(inc) + z, data = d)
  want <- slope_tab(fit)
  res <- without(1L, fit)
  lost <- grepl("inc", res$ame$term) & res$ame$outcome_level != "lo"
  expect_identical(sum(lost), 2L)
  expect_true(all(want$ame$se > 0))
  expect_identical(is.na(res$ame$se), lost)
  expect_equal(res$ame$estimate, want$ame$estimate)
  expect_equal(res$ame$se[!lost], want$ame$se[!lost])
  expect_length(res$said, 1L)
  expect_match(res$said, "AME of `inc`", fixed = TRUE)
})

test_that("a good default step leaves the AME of avg_slopes() as it is", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("betareg")
  d <- slope_data()
  far <- d[d$x > 0, ]
  fits <- list(
    lm(y ~ log1p(x) + z, data = d),
    lm(y ~ sqrt(x) + z, data = far),
    lm(y ~ log(age) + z, data = d),
    glm(yb ~ poly(z, 3), family = binomial, data = d),
    glm(yb ~ qlogis(p), family = binomial, data = d),
    # The derivative in the coefficients is numerical.
    betareg::betareg(p ~ log(age) + z, data = d)
  )
  vars <- c("x", "x", "age", "z", "p", "age")
  for (i in seq_along(fits)) {
    res <- slope_tab(fits[[i]])
    me <- marginaleffects::avg_slopes(fits[[i]], variables = vars[i])
    row <- res$ame[grepl(vars[i], res$ame$term, fixed = TRUE), ]
    expect_identical(nrow(row), 1L)
    expect_equal(row$estimate, me$estimate, tolerance = 1e-12)
    expect_equal(row$se, me$std.error, tolerance = 1e-12)
    expect_identical(res$said, character())
  }
  # An effect of nearly nothing beside a large prediction: rounding is all
  # its slopes differ by, and the default step stays.
  x <- far$x
  at <- function(delta, rows) cbind(5 + 1e-9 * sqrt(x[rows] + delta))
  expect_false(.ame_step_for(at, x)$reduced)
})

test_that("the other predictors keep their AME when one is computed apart", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  d$f <- factor(d$k > 1, labels = c("low", "high"))
  for (rhs in c("log(inc)", "sqrt(x)")) {
    fit <- glm(
      stats::reformulate(c(rhs, "z", "f"), "yb"),
      family = binomial,
      data = d
    )
    me <- marginaleffects::avg_slopes(fit, variables = c("z", "f"))
    for (type in c("slope", "unit")) {
      res <- slope_tab(fit, ame_type = type)
      expect_equal(
        slope_row(res, "fhigh")$estimate,
        me$estimate[me$term == "f"],
        tolerance = 1e-12
      )
    }
    res <- slope_tab(fit)
    expect_equal(
      slope_row(res, "z")$estimate,
      me$estimate[me$term == "z"],
      tolerance = 1e-12
    )
    expect_equal(
      slope_row(res, "z")$se,
      me$std.error[me$term == "z"],
      tolerance = 1e-12
    )
  }
})

test_that("the slope over a step is that of avg_slopes(eps = )", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  fit <- glm(yb ~ log(inc) + z, family = binomial, data = d)
  tab <- .spicy_avg_ame(fit, vcov = stats::vcov(fit))
  at <- .ame_moved_predictions(fit, d, "inc")
  found <- .ame_step_for(at, d$inc)
  expect_true(found$reduced)
  me <- marginaleffects::avg_slopes(fit, variables = "inc", eps = found$step)
  own <- as.data.frame(tab)[tab$term == "inc", ]
  cols <- c("estimate", "std.error", "conf.low", "conf.high", "statistic")
  expect_equal(
    unlist(own[cols]),
    unlist(as.data.frame(me)[cols]),
    tolerance = 1e-10
  )
  expect_equal(
    unname(.ame_jacobian(tab)[tab$term == "inc", ]),
    unname(marginaleffects::components(me, "jacobian")[1L, ]),
    tolerance = 1e-10
  )
})

test_that("the decision does not depend on the unit of the predictor", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  small <- d
  small[c("inc", "x")] <- d[c("inc", "x")] * 1e-9
  ame_of <- function(rhs, data) {
    slope_tab(glm(
      stats::reformulate(c(rhs, "z"), "yb"),
      family = binomial,
      data = data
    ))
  }
  row <- slope_row(ame_of("log(inc)", d), "log(inc)")
  mole <- slope_row(ame_of("log(inc)", small), "log(inc)")
  expect_equal(mole$estimate * 1e-9, row$estimate, tolerance = 1e-7)
  expect_equal(mole$se * 1e-9, row$se, tolerance = 1e-3)
  expect_emptied(
    ame_of("sqrt(x)", small),
    "sqrt(x)",
    "just beside 60 of its 300 observed values",
    edge_note
  )
})

test_that("a value at the edge of the domain empties the AME, and says so", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("MASS")
  d <- slope_data()
  said <- "just beside 60 of its 300 observed values"
  unit <- "Use `ame_type = \"unit\"`"
  for (rhs in c("sqrt(x)", "I(x^1.5)")) {
    res <- slope_tab(glm(
      stats::reformulate(c(rhs, "z"), "yb"),
      family = binomial,
      data = d
    ))
    expect_emptied(res, rhs, said, edge_note)
    expect_match(res$said, unit, fixed = TRUE)
    expect_true(is.finite(slope_row(res, "z")$estimate))
    # Both routes of an lm, without the warning of sqrt() itself.
    fit <- lm(stats::reformulate(c(rhs, "z"), "y"), data = d)
    expect_emptied(slope_tab(fit), rhs, said, edge_note)
    res <- slope_tab(fit, vcov = "CR2", cluster = d$g)
    expect_emptied(res, rhs, said, edge_note)
    expect_true(is.finite(slope_row(res, "z")$estimate))
    # The comparison exists.
    res <- slope_tab(fit, ame_type = "unit")
    expect_true(is.finite(slope_row(res, rhs)$estimate))
    expect_identical(res$said, character())
  }
  # A predictor alone in its model, per category and cluster-robust.
  fit <- MASS::polr(yo ~ sqrt(x), data = d, Hess = TRUE)
  res <- slope_tab(fit)
  expect_emptied(res, "sqrt(x)", said, edge_note)
  expect_identical(nrow(slope_row(res, "sqrt(x)")), 3L)
  fit <- glm(yb ~ sqrt(x), family = binomial, data = d)
  res <- slope_tab(fit, vcov = "CR2", cluster = d$g)
  expect_emptied(res, "sqrt(x)", said, edge_note)
  # No unit increase to advise for a proportion observed at 0 and 1.
  d$p[1:4] <- c(0, 0, 1, 1)
  fit <- lm(y ~ asin(sqrt(p)) + z, data = d)
  res <- slope_tab(fit)
  expect_emptied(res, "asin(sqrt(p))", "just beside 4 of its 300", edge_note)
  expect_no_match(res$said, unit, fixed = TRUE)
})

test_that("a column of a basis has the slope of its coefficient", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  # The first column of poly() is the predictor, centered and scaled.
  twin <- lm(y ~ inc + z, data = d)
  fit <- lm(y ~ poly(inc, 2)[, 1] + z, data = d)
  row <- slope_tab(fit)$ame
  expect_equal(
    row$estimate[row$term != "z"],
    unname(stats::coef(twin)["inc"]),
    tolerance = 1e-6
  )
  fit <- glm(yb ~ poly(inc, 2)[, 1], family = binomial, data = d)
  twin <- glm(yb ~ inc, family = binomial, data = d)
  expect_equal(
    slope_tab(fit)$ame$estimate,
    slope_tab(twin)$ame$estimate,
    tolerance = 1e-6
  )
})

test_that("an increase out of the domain empties the AME of \"unit\" and \"sd\"", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- slope_data()
  above <- sum(d$p + stats::sd(d$p) >= 1)
  fits <- list(
    lm(y ~ qlogis(p) + z, data = d),
    glm(yb ~ qlogis(p), family = binomial, data = d)
  )
  for (fit in fits) {
    for (vcov in c("classical", "CR2")) {
      run <- function(type) {
        slope_tab(
          fit,
          ame_type = type,
          vcov = vcov,
          cluster = if (vcov == "CR2") d$g
        )
      }
      said <- "one unit above 300 of its 300 observed values"
      expect_emptied(run("unit"), "qlogis(p)", said, gap_note)
      said <- sprintf(
        "one standard deviation above %d of its 300 observed values",
        above
      )
      res <- run("sd")
      expect_emptied(res, "qlogis(p)", said, gap_note)
      expect_no_match(res$said, "ame_type", fixed = TRUE)
    }
  }
})

test_that("a slope that depends on every step is not reported", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  # The slope at 1 grows without end as the step falls.
  x <- c(1, 2, 3, 5)
  at <- function(delta, rows) {
    u <- x[rows] + delta - 1
    cbind(a = sign(u) * abs(u)^(1 / 3))
  }
  found <- .ame_step_for(at, x)
  expect_identical(found$reason, "unsettled")
  expect_true(found$unit)
  expect_identical(found$groups, "a")
  # In a table.
  d <- slope_data()
  root3 <- function(u) sign(u) * abs(u)^(1 / 3)
  fit <- lm(y ~ root3(x) + z, data = d)
  expect_emptied(
    slope_tab(fit),
    "root3(x)",
    "does not settle as the step of the numerical derivative decreases",
    "average slope does not settle"
  )
})

test_that("a row without a prediction at its own value is no row of the AME", {
  skip_on_cran()
  x <- c(-1, 1, 4, 100)
  at <- function(delta, rows) {
    cbind(suppressWarnings(sqrt(x[rows] + delta)))
  }
  found <- .ame_step_for(at, x)
  expect_null(found$reason)
  # A tenth of the default one, over which sqrt() bends at 1.
  expect_equal(found$step, 1e-4 * 101 / 10)
  # Nor is a row of zero weight, or without a value.
  x <- c(0, 1, 4, NA)
  expect_identical(.ame_step_for(at, x)$k, 1L)
  expect_null(.ame_step_for(at, x, w = c(0, 1, 1, 1))$reason)
  expect_false(.ame_step_for(at, x, gap = 1)$reduced)
  expect_identical(.ame_step_for(at, x, gap = -2)$k, 2L)
})

test_that("the transforms that are checked", {
  skip_on_cran()
  e <- function(text) .ame_regular_in(str2lang(text), "x")
  for (ok in c(
    "x",
    "log(z)",
    "I((x - m)^2) / 3",
    "splines::ns(x, 3)",
    "poly(x, 2)",
    "exp(x) * z",
    "i(g, x)"
  )) {
    expect_true(e(ok), label = ok)
  }
  for (no in c(
    "log(x)",
    "x^1.5",
    "x^-1",
    "x^k",
    "2^x",
    "1 / x",
    "f(x)",
    "base::log(x)",
    "poly(sqrt(x), 2)",
    "(function(u) u)(x)"
  )) {
    expect_false(e(no), label = no)
  }
  # A variable held as classes or a 0/1 one is compared by level, and a fit
  # without terms has every number checked.
  d <- slope_data()
  d$b <- rep(0:1, 150)
  fit <- lm(y ~ factor(k) + sqrt(b) + log(inc) + z, data = d)
  vars <- c("k", "b", "inc", "z")
  expect_identical(.ame_step_vars(fit, vars, d), "inc")
  expect_identical(.ame_irregular(list(), "z"), "z")
  expect_identical(.ame_irregular(fit, "other"), "other")
  # The second variable of `i()` is a number, unless it is written `i.b`.
  skip_if_not_installed("fixest")
  by_level <- function(f) .ame_by_level(fixest::feols(f, d))
  expect_setequal(by_level(y ~ i(k, inc)), "k")
  expect_setequal(by_level(y ~ i(k, i.b)), c("k", "b"))
})

test_that("a jump of the prediction is said once", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  fit <- lm(y ~ sqrt(x) + I(x <= 1) + z, data = d)
  res <- slope_tab(fit)
  expect_length(res$said, 1L)
  expect_match(res$said, "jumps at a threshold", fixed = TRUE)
  expect_no_match(res$note, edge_note, fixed = TRUE)
})

test_that("a variable of an offset alone is neither checked aloud nor shown", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  fit <- glm(cnt ~ z + offset(log(inc)), family = poisson, data = d)
  res <- slope_tab(fit)
  expect_identical(res$said, character())
  expect_identical(res$ame$term, "z")
  expect_equal(
    res$ame$estimate,
    mean(stats::fitted(fit)) * stats::coef(fit)[["z"]],
    tolerance = 1e-6
  )
})

test_that("the coefficients without a variance do not stop the table", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  # The variance of the coefficients, by name or by position. One it does not
  # hold has none.
  V <- matrix(c(4, 1, 2, 1, 5, 3, 2, 3, 6), 3L)
  expect_equal(.ame_on_coefs(V, c(u = 1, v = 1, w = 1)), V)
  dimnames(V) <- list(c("c", "b", "a"), c("c", "b", "a"))
  expect_equal(
    .ame_on_coefs(V, c("cond~a" = 1, c = 1)),
    matrix(c(6, 2, 2, 4), 2)
  )
  expect_equal(.ame_on_coefs(V, c(b = 1, u = 1)), diag(c(5, 0)))
  d <- slope_data()
  fit <- MASS::polr(yo ~ log(inc) + z, data = d, Hess = TRUE)
  V <- stats::vcov(fit)
  # The derivative of marginaleffects stands when it suits, but over a reduced
  # step, and when there is no variance.
  ask <- function(vcov, fit) {
    marginaleffects::avg_slopes(fit, variables = "z", vcov = vcov)
  }
  expect_null(.ame_axes(ask(V, fit), fit))
  expect_identical(nrow(.ame_axes(ask(V, fit), fit, reduced = TRUE)$V), 4L)
  expect_null(.ame_axes(ask(NA * V, fit), fit, reduced = TRUE))
  expect_null(.ame_axes(ask(FALSE, fit), fit, reduced = TRUE))
  V["z", ] <- V[, "z"] <- 0
  tab <- .spicy_avg_ame(fit, vcov = V)
  own <- tab[tab$term == "inc", ]
  expect_identical(nrow(own), 3L)
  expect_true(all(is.finite(own$std.error)))
})

test_that("the notes are French in a French table", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  withr::local_options(spicy.language = "fr")
  d <- slope_data()
  root3 <- function(u) sign(u) * abs(u)^(1 / 3)
  notes <- list(
    slope_tab(lm(y ~ sqrt(x), data = d))$note,
    slope_tab(lm(y ~ qlogis(p), data = d), ame_type = "unit")$note,
    slope_tab(lm(y ~ root3(x), data = d))$note
  )
  expect_match(notes[[1L]], "sont au bord du domaine de sa transformation")
  expect_match(notes[[2L]], "fait sortir certaines valeurs du domaine")
  expect_match(notes[[3L]], "la pente moyenne ne se stabilise pas")
})

test_that("imputed data give one warning, whatever the counts", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mice")
  fits <- lapply(1:3, function(k) {
    d <- slope_data()
    d$x[60 + seq_len(k)] <- 0
    lm(y ~ sqrt(x) + z, data = d)
  })
  res <- slope_tab(mice::as.mira(fits))
  expect_emptied(res, "sqrt(x)", "does not exist just beside", edge_note)
})

test_that("a predict() method that stops on a missing term is asked by row", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  fits <- list(
    sqrt = glm(yb ~ sqrt(x) + z, family = binomial, data = d),
    log = glm(yb ~ log(inc) + z, family = binomial, data = d),
    edge = glm(yb ~ qlogis(p), family = binomial, data = d)
  )
  asked <- function() {
    of <- function(fit, v, ...) {
      .ame_step_for(.ame_moved_predictions(fit, d, v), d[[v]], ...)
    }
    list(
      of(fits$sqrt, "x"),
      of(fits$log, "inc"),
      of(fits$edge, "p"),
      # No row has its prediction.
      of(fits$edge, "p", gap = 1)
    )
  }
  whole <- asked()
  expect_identical(whole[[1L]]$reason, "domain")
  expect_true(whole[[2L]]$reduced)
  expect_identical(whole[[4L]]$k, 300L)
  # rstanarm stops, and others leave the row out.
  own <- marginaleffects::get_predict
  stops <- 0
  local_mocked_bindings(
    get_predict = function(model, newdata, ...) {
      p <- own(model, newdata = newdata, ...)
      if (anyNA(p$estimate)) {
        stops <<- stops + 1
        stop("length of 'dimnames' [2] not equal to array extent")
      }
      p
    },
    .package = "marginaleffects"
  )
  expect_equal(asked(), whole)
  expect_gt(stops, 0)
  stops <- 0
  local_mocked_bindings(
    get_predict = function(model, newdata, ...) {
      p <- own(model, newdata = newdata, ...)
      stops <<- stops + anyNA(p$estimate)
      p[!is.na(p$estimate), ]
    },
    .package = "marginaleffects"
  )
  expect_equal(asked(), whole)
  expect_gt(stops, 0)
  # An error of its own reaches the caller.
  local_mocked_bindings(
    get_predict = function(...) stop("no prediction"),
    .package = "marginaleffects"
  )
  at <- .ame_moved_predictions(fits$log, d, "inc")
  expect_error(at(0, 1:3), "no prediction")
})

test_that("the draws of a Bayesian slope are those of its step (Stan)", {
  .skip_unless_local_stan()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("rstanarm")
  fit <- .stan_cached_fit(
    "rstanarm_slope_step",
    .STAN_CACHE_PKGS_RSTANARM,
    function() {
      set.seed(4)
      d <- data.frame(
        x = c(rep(0, 40), stats::runif(160, 0.2, 4)),
        inc = exp(stats::runif(200, log(10), log(5e5)))
      )
      d$yb <- stats::rbinom(200, 1, stats::plogis(-1 + 0.2 * log(d$inc)))
      suppressWarnings(rstanarm::stan_glm(
        yb ~ log(inc) + sqrt(x),
        data = d,
        family = stats::binomial(),
        chains = 2,
        iter = 1000,
        refresh = 0,
        seed = 1
      ))
    }
  )
  res <- slope_tab(fit)
  d <- fit$data
  b <- as.matrix(fit)
  eta <- b[, 1L] + outer(b[, 2L], log(d$inc)) + outer(b[, 3L], sqrt(d$x))
  slope <- colMeans(t(stats::dlogis(eta) * b[, 2L]) / d$inc)
  row <- slope_row(res, "log(inc)")
  expect_equal(row$estimate, stats::median(slope), tolerance = 1e-6)
  expect_equal(row$se, stats::mad(slope), tolerance = 1e-6)
  # rstanarm stops on a row without a prediction.
  expect_emptied(
    res,
    "sqrt(x)",
    "just beside 40 of its 200 observed values",
    edge_note
  )
  expect_identical(res$ame$outcome_level, rep(NA_character_, 2L))
})

test_that("the sole group of a Bayesian prediction is no category", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  fit <- glm(yb ~ log(inc) + sqrt(x), family = binomial, data = d)
  # Draws of the coefficients, and predictions as those of a Bayesian fit.
  set.seed(5)
  se <- sqrt(diag(stats::vcov(fit)))
  b <- t(stats::coef(fit) + se * matrix(stats::rnorm(120), 3L))
  local_mocked_bindings(
    get_predict = function(model, newdata, ...) {
      X <- cbind(1, log(newdata$inc), suppressWarnings(sqrt(newdata$x)))
      p <- data.frame(
        rowid = newdata$rowid,
        group = "main_marginaleffect",
        estimate = 0
      )
      attr(p, "posterior_draws") <- stats::plogis(tcrossprod(X, b))
      p
    },
    .package = "marginaleffects"
  )
  tab <- .compute_bayes_ame_table(fit, 0.95)
  expect_setequal(tab$term, c("inc", "x"))
  expect_null(tab$group)
  eta <- b[, 1L] + outer(b[, 2L], log(d$inc)) + outer(b[, 3L], sqrt(d$x))
  slope <- colMeans(t(stats::dlogis(eta) * b[, 2L]) / d$inc)
  row <- tab[tab$term == "inc", ]
  # The slope is a difference over its step: 4e-7 from the closed form on
  # Windows, more on another platform.
  expect_equal(row$estimate, stats::median(slope), tolerance = 1e-4)
  expect_equal(row$std.error, stats::mad(slope), tolerance = 1e-4)
})

test_that("a check that fails is said, and the AME computed all the same", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mice")
  d <- slope_data()
  fit <- glm(yb ~ log(age) + z, family = binomial, data = d)
  me <- marginaleffects::avg_slopes(fit, variables = "age")
  local_mocked_bindings(
    .ame_moved_predictions = function(...) {
      function(delta, rows) stop("no prediction\nof this model")
    }
  )
  said <- capture_warnings(res <- slope_tab(fit))
  expect_length(said, 1L)
  expect_match(said, "The step of the AME of `age` could not be checked.")
  expect_match(said, "Reason: no prediction of this model")
  expect_match(said, "default step, 1e-4 times the range")
  expect_equal(
    slope_row(res, "log(age)")$estimate,
    me$estimate,
    tolerance = 1e-12
  )
  expect_warning(
    slope_tab(fit, ame_type = "unit"),
    "increase of `age` could not be checked",
    class = "spicy_caveat"
  )
  # Once for imputed data.
  fits <- lapply(1:3, function(k) {
    glm(yb ~ log(age), family = binomial, data = slope_data(seed = k))
  })
  said <- capture_warnings(slope_tab(mice::as.mira(fits)))
  expect_length(grep("could not be checked", said), 1L)
})

test_that("the step checked is the one marginaleffects takes", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  d <- slope_data()
  fit <- lm(yi ~ log(inc) + z, data = d)
  # Over these rows alone a step of 0.01 would do. That of the model, 50,
  # loses those below 25.
  some <- d
  some$inc <- stats::runif(nrow(d), 20, 100)
  tab <- .spicy_avg_ame(fit, newdata = some)
  expect_equal(
    tab$estimate[tab$term == "inc"],
    stats::coef(fit)[["log(inc)"]] * mean(1 / some$inc),
    tolerance = 1e-6
  )
  expect_equal(.ame_engine_step(fit, "inc"), 1e-4 * diff(range(d$inc)))
  # The data attached to the fit come first.
  expect_equal(
    .ame_engine_step(marginaleffects::set_modeldata(fit, some), "inc"),
    1e-4 * diff(range(some$inc))
  )
  expect_null(.ame_engine_step(fit, "absent"))
  expect_null(.ame_engine_step(list(), "inc"))
})

# By class of model: its formula, `RHS` standing for the predictors, its
# call, and the derivative of its prediction in its linear predictor, a
# column per outcome category (none for a linear model, where it is 1).
slope_classes <- list(
  gam = list(
    form = "yb ~ RHS",
    fit = quote(mgcv::gam(f, family = binomial, data = d)),
    rate = function(fit) stats::dlogis(fit$linear.predictors)
  ),
  gls = list(form = "yi ~ RHS", fit = quote(nlme::gls(f, data = d))),
  lme = list(
    form = "yg ~ RHS",
    fit = quote(nlme::lme(f, data = d, random = ~ 1 | g))
  ),
  lmer = list(
    form = "yg ~ RHS + (1 | g)",
    fit = quote(lme4::lmer(f, data = d))
  ),
  glmmTMB = list(
    form = "yg ~ RHS + (1 | g)",
    fit = quote(glmmTMB::glmmTMB(f, data = d))
  ),
  plm = list(
    form = "yg ~ RHS",
    fit = quote(plm::plm(f, data = d, index = c("g", "wave")))
  ),
  ivreg = list(
    form = "yi ~ RHS + age | RHS + log(age)",
    fit = quote(ivreg::ivreg(f, data = d))
  ),
  svyglm = list(
    form = "yi ~ RHS",
    fit = quote(survey::svyglm(
      f,
      design = survey::svydesign(ids = ~1, weights = ~w, data = d)
    ))
  ),
  betareg = list(
    form = "p ~ RHS",
    fit = quote(betareg::betareg(f, data = d)),
    rate = function(fit) stats::fitted(fit) * (1 - stats::fitted(fit))
  ),
  zeroinfl = list(
    form = "cnt ~ RHS | 1",
    fit = quote(pscl::zeroinfl(f, data = d)),
    rate = function(fit) stats::fitted(fit)
  ),
  # The mean of the positive counts is l / (1 - exp(-l)).
  hurdle = list(
    form = "cnt ~ RHS | 1",
    fit = quote(pscl::hurdle(f, data = d)),
    rate = function(fit) {
      l <- stats::predict(fit, type = "count")
      stats::fitted(fit) * (1 - l / expm1(l))
    }
  ),
  # The AME is that of the median.
  survreg = list(
    form = "survival::Surv(time, event) ~ RHS",
    fit = quote(survival::survreg(f, data = d, dist = "lognormal")),
    rate = function(fit) exp(fit$linear.predictors)
  ),
  # P(Y <= j) grows with the linear predictor.
  vglm = list(
    form = "yo ~ RHS",
    fit = quote(VGAM::vglm(f, VGAM::cumulative(parallel = TRUE), data = d)),
    rate = function(fit) {
      below <- t(apply(VGAM::fitted(fit), 1L, cumsum))[, 1:2]
      cut <- below * (1 - below)
      cbind(cut[, 1L], cut[, 2L] - cut[, 1L], -cut[, 2L])
    }
  )
)

for (id in names(slope_classes)) {
  test_that(paste("the average slope is exact, or not given:", id), {
    skip_on_cran()
    skip_if_not_installed("marginaleffects")
    case <- slope_classes[[id]]
    skip_if_not_installed(as.character(case$fit[[1L]][[2L]]))
    d <- slope_data()
    w <- if (id == "svyglm") d$w else rep(1, nrow(d))
    # The formula in the call, as a user writes it.
    fit_of <- function(rhs) {
      f <- stats::as.formula(gsub("RHS", rhs, case$form, fixed = TRUE))
      eval(do.call(substitute, list(case$fit, list(f = f))))
    }
    # The mean of the coefficient of `term` times `by` and the rate.
    average <- function(fit, res, term, by) {
      b <- res$b$estimate[sub("^.*: ", "", res$b$term) == term][1L]
      rate <- if (is.null(case$rate)) rep(1, nrow(d)) else case$rate(fit)
      unname(b * colSums(as.matrix(rate) * by * w) / sum(w))
    }
    fit <- fit_of("log(inc) + z")
    res <- slope_tab(fit)
    exact <- average(fit, res, "log(inc)", 1 / d$inc)
    row <- expect_exact_row(res, "log(inc)", exact)
    if (is.null(case$rate)) {
      se <- res$b$se[res$b$term == "log(inc)"]
      expect_equal(row$se, se * sum(w / d$inc) / sum(w), tolerance = 1e-3)
    }
    # No slope at 0, and the other predictor keeps its own.
    fit <- fit_of("sqrt(x) + z")
    res <- slope_tab(fit)
    said <- "just beside 60 of its 300 observed values"
    expect_emptied(res, "sqrt(x)", said, edge_note)
    exact <- average(fit, res, "z", 1)
    expect_equal(slope_row(res, "z")$estimate, exact, tolerance = 1e-6)
  })
}

test_that("a multinomial fit says the AME it cannot give", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- slope_data()
  d$two <- factor(d$yb, labels = c("no", "yes"))
  # The formula in the call, which the standard errors evaluate again.
  multi <- function(f) {
    eval(bquote(nnet::multinom(.(f), d, trace = FALSE, reltol = 1e-12)))
  }
  said <- "just beside 60 of its 300 observed values"
  for (f in list(yo ~ sqrt(x) + z, two ~ sqrt(x) + z)) {
    res <- slope_tab(multi(f))
    expect_emptied(res, "sqrt(x)", said, edge_note)
    # One row per category, as the other predictor.
    kept <- slope_row(res, "z")
    expect_true(all(is.finite(kept$estimate) & kept$se > 0))
    expect_setequal(slope_row(res, "sqrt(x)")$outcome_level, kept$outcome_level)
  }
  # Every row is lost to the increase of one unit, some to that of one SD.
  fit <- multi(yo ~ qlogis(p) + z)
  above <- sum(d$p + stats::sd(d$p) >= 1)
  said <- c(
    unit = "one unit above 300 of its 300 observed values",
    sd = sprintf("one standard deviation above %d of its 300", above)
  )
  for (type in names(said)) {
    res <- slope_tab(fit, ame_type = type)
    expect_emptied(res, "qlogis(p)", said[[type]], gap_note)
    expect_identical(nrow(slope_row(res, "qlogis(p)")), 3L)
    expect_true(all(is.finite(slope_row(res, "z")$estimate)))
  }
})

test_that("the average slope through a smooth of a transform is exact (gam)", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  d <- slope_data()
  fit <- mgcv::gam(yi ~ s(log(inc)) + z, data = d)
  at <- function(by) stats::predict(fit, transform(d, inc = inc * by))
  exact <- mean((at(1 + 1e-5) - at(1 - 1e-5)) / (2e-5 * d$inc))
  expect_exact(fit, "log(inc)", exact)
  # Where the rows without a prediction stop predict().
  expect_emptied(
    slope_tab(mgcv::gam(yi ~ s(sqrt(x)) + z, data = d)),
    "sqrt(x)",
    "just beside 60 of its 300 observed values",
    edge_note
  )
})

test_that("a few far values do not set the step of the others", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- slope_data()
  # A step of 1e5 takes the others from one flat end of the curve to the
  # other: a slope of 0, at the next tenth too.
  d$far <- replace(d$x, 300, 1e9)
  by <- 2 * d$far * (d$far < 10)
  fit <- glm(yb ~ I(pmin(far, 10)^2) + z, family = binomial, data = d)
  v <- stats::dlogis(fit$linear.predictors)
  expect_exact(fit, "I(pmin(far, 10)^2)", stats::coef(fit)[[2L]] * mean(v * by))
  fit <- lm(y ~ I(pmin(far, 10)^2) + z, data = d)
  exact <- stats::coef(fit)[[2L]] * mean(by)
  expect_exact(fit, "I(pmin(far, 10)^2)", exact)
  expect_exact(
    fit,
    "I(pmin(far, 10)^2)",
    exact,
    vcov = "CR2",
    cluster = d$g
  )
  # As it is, in a logit whose curve a step of 100 takes from 0 to 1.
  d$far <- replace(d$x, 300, 1e6)
  d$hit <- stats::rbinom(300, 1, stats::plogis(-1 + 0.5 * d$far))
  # glm() warns of the far value, whose probability is 1.
  fit <- suppressWarnings(glm(hit ~ far + z, family = binomial, data = d))
  v <- stats::dlogis(fit$linear.predictors)
  expect_exact(fit, "far", stats::coef(fit)[["far"]] * mean(v))
  # Down to the scale of the others, whatever the distance.
  for (size in c(1e9, 1e12, 1e14, 1e18)) {
    d$far <- replace(d$x + 0.2, 300, size)
    fit <- lm(y ~ log(far) + z, data = d)
    exact <- stats::coef(fit)[[2L]] * mean(1 / d$far)
    expect_exact(fit, "log(far)", exact)
    expect_exact(fit, "log(far)", exact, vcov = "CR2", cluster = d$g)
  }
  # A code, in a model that is linear in it: the default step is good.
  d$code <- replace(d$age, 1:180, 99999)
  d$year <- 1990 + d$k + d$age
  fit <- lm(yi ~ code + year + I(year^2), data = d)
  expect_exact(fit, "code", stats::coef(fit)[["code"]])
  x <- d$code
  at <- function(delta, rows) cbind(5 + 1e-7 * (x[rows] + delta))
  expect_false(.ame_step_for(at, x)$reduced)
})

test_that("terms that cancel out do not refuse a good step", {
  skip_on_cran()
  # The square of a year that is not centered, beside an effect of 0.001.
  set.seed(1)
  x <- stats::rlnorm(400, 3, 0.5)
  year <- sample(1990:2024, 400, TRUE)
  at <- function(delta, rows) {
    cbind(year[rows]^2 + 0.001 * (x[rows] + delta) - year[rows]^2)
  }
  expect_false(.ame_step_for(at, x)$reduced)
  # A jump at the observed values is no rounding, for the size of the terms.
  at <- function(delta, rows) cbind(x[rows] + delta + 1e-3 * (delta > 0))
  expect_identical(.ame_step_for(at, x)$reason, "unsettled")
})

test_that("a predictor with a single value has a step of its own size", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  d <- slope_data()
  for (value in c(3, 3e-9, 3e9)) {
    d$one <- value
    fit <- lm(yi ~ log(one):z, data = d)
    exact <- stats::coef(fit)[[2L]] * mean(d$z) / value
    expect_exact(fit, "log(one)", exact)
    expect_exact(fit, "log(one)", exact, vcov = "CR2", cluster = d$g)
  }
  expect_equal(.ame_default_step(c(3, NA, 3)), 3e-4)
  expect_identical(.ame_default_step(c(0, 0)), 1e-4)
})

test_that("values far from 0 for their range do not round the step", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("betareg")
  d <- slope_data()
  d$hit <- stats::rbinom(300, 1, stats::plogis(0.3 + 0.7 * d$z))
  d$share <- stats::plogis(0.2 + 0.5 * d$z + d$p)
  # x + h / 2 and x - h / 2 are rounded alike in every row: these slopes were
  # off by 2e-4 and more, 18 percent at 1e12.
  for (m in c(1.7e9, 1e11, 1e12)) {
    d$far <- m + d$z
    fit <- eval(bquote(glm(hit ~ I(far - .(m)), family = binomial, data = d)))
    b <- stats::coef(fit)[2L]
    v <- stats::dlogis(fit$linear.predictors)
    expect_exact(fit, names(b), b[[1L]] * mean(v))
    fit <- eval(bquote(betareg::betareg(share ~ I(far - .(m)), data = d)))
    b <- stats::coef(fit)[2L]
    mu <- stats::fitted(fit)
    expect_exact(fit, names(b), b[[1L]] * mean(mu * (1 - mu)))
    fit <- eval(bquote(lm(yi ~ I((far - .(m - 3))^2), data = d)))
    b <- stats::coef(fit)[2L]
    exact <- b[[1L]] * mean(2 * (d$far - (m - 3)))
    expect_exact(fit, names(b), exact)
    expect_exact(fit, names(b), exact, vcov = "CR2", cluster = d$g)
  }
  # Values a step of their own size takes from one end of the curve to the
  # other, and that can tell no smaller one: no AME, and its reason.
  d$far <- 1e15 + d$z
  fit <- glm(hit ~ I(far - 1e15), family = binomial, data = d)
  res <- slope_tab(fit)
  expect_identical(
    slope_row(res, names(stats::coef(fit))[2L])$estimate,
    NA_real_
  )
  expect_length(res$said, 1L)
  # A column of one value, but for its rounding, whose slope was 0.
  d$one <- 0.3 * (1 + .Machine$double.eps * (d$p > 0.5))
  expect_length(unique(d$one), 2L)
  fit <- lm(yi ~ I(exp(one)):z, data = d)
  exact <- stats::coef(fit)[[2L]] * mean(exp(d$one) * d$z)
  expect_exact(fit, "I(exp(one))", exact)
  expect_exact(fit, "I(exp(one))", exact, vcov = "CR2", cluster = d$g)
  # Half a power of two is added to these values without rounding.
  expect_equal(.ame_default_step(1.7e9 + c(0, 60)), 2^-7)
})

test_that("values of order 1e-9 are not taken for 0 and 1", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  d <- slope_data()
  d$mole <- (d$x + 0.2) * 1e-9
  fit <- glm(yb ~ sqrt(mole) + z, family = binomial, data = d)
  v <- stats::dlogis(fit$linear.predictors)
  exact <- stats::coef(fit)[[2L]] * mean(v / (2 * sqrt(d$mole)))
  expect_exact(fit, "sqrt(mole)", exact)
  # Bare, and for an increase of one unit.
  fit <- glm(yb ~ mole + z, family = binomial, data = d)
  lp <- fit$linear.predictors
  b <- stats::coef(fit)[[2L]]
  expect_exact(fit, "mole", b * mean(stats::dlogis(lp)))
  expect_exact(
    fit,
    "mole",
    mean(stats::plogis(lp + b) - stats::plogis(lp)),
    ame_type = "unit"
  )
  # The data gone: the values are found again from their root.
  gone <- local({
    local <- d
    f <- yb ~ sqrt(mole) + z
    environment(f) <- globalenv()
    eval(bquote(glm(.(f), family = binomial, data = local)))
  })
  expect_warning(expect_exact(gone, "sqrt(mole)", exact), "on the model frame")
})

test_that("the standard error does not depend on the unit of a predictor", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("rms")
  d <- slope_data()
  d$off <- d$z / 2
  x <- d$x + 0.2
  # The variance insight reads, the derivative of marginaleffects, and that of
  # an ordinal fit with an offset (lrm() inverts no information beyond 1e6).
  fits <- expression(
    mgcv::gam(yb ~ log(x) + x + z, family = binomial, data = d),
    mgcv::gam(yb ~ x + z, family = binomial, data = d),
    rms::lrm(yo ~ x + offset(off), data = d, x = TRUE, y = TRUE)
  )
  units <- list(c(1e-9, 1e9), c(1e-9, 1e9), c(1e-6, 1e6))
  for (i in seq_along(fits)) {
    d$x <- x
    whole <- slope_tab(eval(fits[[i]]))$ame
    expect_true(all(whole$se > 0))
    for (unit in units[[i]]) {
      d$x <- x * unit
      ame <- slope_tab(eval(fits[[i]]))$ame
      by <- ifelse(whole$term == "z", 1, unit)
      expect_equal(ame$estimate * by, whole$estimate, tolerance = 1e-6)
      expect_equal(ame$se * by, whole$se, tolerance = 1e-3)
    }
  }
  # No effect at all, by design: the slope of a row is then p (1 - p) times
  # the coefficient, and so is the standard error.
  even <- data.frame(
    x = rep(c(-2, -1, 1, 2), each = 5) * 1e-4,
    hit = rep(c(1, 1, 0, 0, 0), 4)
  )
  res <- slope_tab(mgcv::gam(hit ~ x, family = binomial, data = even))
  expect_equal(slope_row(res, "x")$se, res$b$se[2L] * 0.24, tolerance = 1e-3)
})

test_that("the standard error holds beside a year and its square", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("betareg")
  skip_if_not_installed("mgcv")
  # The derivative of these AMEs in the coefficients is numerical: that of a
  # glm too, beside an offset or an aliased coefficient. The slope of income is
  # taken over a reduced step.
  d <- year_data()
  fits <- expression(
    betareg::betareg(share ~ log(inc) + z + year + I(year^2), data = d),
    mgcv::gam(
      hit ~ log(inc) + z + year + I(year^2),
      family = binomial,
      data = d
    ),
    glm(
      cases ~ log(inc) + z + year + I(year^2) + offset(log(pop)),
      family = poisson,
      data = d
    ),
    glm(
      hit ~ log(inc) + z + I(2 * z) + year + I(year^2),
      family = binomial,
      data = d
    )
  )
  for (fit in as.list(fits)) {
    expect_same_since(fit, d, 3L)
  }
  # Under this option marginaleffects leaves its derivative out of its table.
  withr::local_options(marginaleffects_lean = TRUE)
  expect_same_since(fits[[2L]], d, 3L)
})

test_that("the standard error holds however the year is written", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("ordinal")
  d <- year_data()
  fits <- expression(
    mgcv::gam(
      hit ~ log(inc) + z + poly(year, 2, raw = TRUE),
      family = binomial,
      data = d
    ),
    mgcv::gam(hit ~ log(inc) + z * year, family = binomial, data = d),
    mgcv::gam(
      hit ~ log(inc) + z + splines::ns(year, 3),
      family = binomial,
      data = d
    )
  )
  for (fit in as.list(fits)) {
    expect_same_since(fit, d, 3L)
  }
  # By category. clm() warns of the scale of the year.
  expect_same_since(
    quote(suppressWarnings(ordinal::clm(yo ~ log(inc) + z * year, data = d))),
    d,
    9L
  )
})

test_that("the variables compared by level stay so beside a year", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  d <- year_data()
  d$sex <- factor(ifelse(d$p > 0.5, "f", "m"))
  fit <- quote(mgcv::gam(
    hit ~ log(inc) + factor(deg) + as.logical(own) + sex + year + I(year^2),
    family = binomial,
    data = d
  ))
  for (type in c("slope", "unit")) {
    expect_same_since(fit, d, 6L, ame_type = type)
  }
})

test_that("the robust standard error holds beside a year", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("betareg")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  d <- year_data()
  # The variance over as many clusters as coefficients is singular: the moves
  # go by that of the fit.
  expect_same_since(
    quote(betareg::betareg(share ~ log(inc) + z + year, data = d)),
    d,
    3L,
    vcov = "CR0",
    cluster = d$site
  )
  # The degrees of freedom rest on the same derivative.
  fit <- quote(glm(
    cases ~ log(inc) + z + year + offset(log(pop)),
    family = poisson,
    data = d
  ))
  res <- expect_same_since(fit, d, 3L, vcov = "CR2", cluster = d$g)
  expect_true(all(is.finite(res[[1L]]$df)))
  expect_lt(max(abs(res[[2L]]$df / res[[1L]]$df - 1)), 1e-3)
})

test_that("the AME of an lm keep the t test of its coefficients", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  # The residual df are asked of marginaleffects by their name.
  d <- year_data()
  fit <- quote(lm(yi ~ log(inc) + z + year + I(year^2) + offset(p), data = d))
  expect_same_since(fit, d, 3L, vcov = "HC3")
  d$year <- 2007 + d$year
  res <- slope_tab(eval(fit), vcov = "HC3")
  ame <- slope_row(res, "z")
  b <- res$b[res$b$term == "z", ]
  expect_equal(ame$df, 295)
  expect_equal(ame$statistic, b$statistic, tolerance = 1e-3)
  expect_equal(ame$ci_low, b$ci_low, tolerance = 1e-3)
  expect_equal(ame$ci_high, b$ci_high, tolerance = 1e-3)
  # An outcome of 0: coefficients and AME of 0, without error, have no test.
  d$none <- 0
  res <- slope_tab(lm(none ~ year + z, data = d))
  expect_identical(res$ame$term, c("year", "z"))
  expect_true(all(res$ame$estimate == 0 & res$ame$se == 0))
  expect_true(all(is.na(res$ame$p_value)))
  expect_true(all(res$b$se == 0) && all(is.na(res$b$p_value)))
})

test_that("a predictor without an AME leaves the others their robust one", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("clubSandwich")
  # Beside an aliased coefficient, which has no column in the derivative.
  d <- slope_data()
  fit <- glm(yb ~ sqrt(x) + z, family = binomial, data = d)
  twice <- glm(yb ~ sqrt(x) + z + I(2 * z), family = binomial, data = d)
  for (type in c("CR0", "CR2")) {
    want <- slope_row(slope_tab(fit, vcov = type, cluster = d$g), "z")
    res <- slope_tab(twice, vcov = type, cluster = d$g)
    expect_emptied(res, "sqrt(x)", "does not exist just beside 60", edge_note)
    row <- slope_row(res, "z")
    expect_gt(row$se, 0)
    expect_equal(row$estimate, want$estimate, tolerance = 1e-6)
    expect_equal(row$se, want$se, tolerance = 1e-3)
    expect_equal(row$df, want$df, tolerance = 1e-2)
  }
})

test_that("the axes move the coefficients of a glmmTMB fit", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("glmmTMB")
  # The fit holds no coefficient that predict() reads. One is held by `map`,
  # and has no variance.
  d <- year_data()
  d$year <- 2007 + d$year
  fit <- glmmTMB::glmmTMB(
    cases ~ log(inc) + z + year + offset(log(pop)),
    family = poisson,
    data = d,
    start = list(beta = c(0, 0, 0.3, 0)),
    map = list(beta = factor(c(1, 2, NA, 3)))
  )
  b <- glmmTMB::fixef(fit)$cond
  expect_equal(b[["z"]], 0.3)
  # The delta method by hand. The slope of a row is b * at * mu, `at` being the
  # derivative of the term in its predictor. The derivative of that slope in a
  # coefficient is the slope times its column, and at * mu more for that of the
  # term.
  mu <- stats::fitted(fit)
  X <- cbind(1, log(d$inc), d$year)
  V <- .fit_vcov(fit)[c(1, 2, 4), c(1, 2, 4)]
  res <- slope_tab(fit)
  at <- list("log(inc)" = 1 / d$inc, year = rep(1, 300))
  for (i in seq_along(at)) {
    term <- names(at)[i]
    J <- colMeans(b[[term]] * at[[i]] * mu * X)
    J[i + 1L] <- J[i + 1L] + mean(at[[i]] * mu)
    row <- expect_exact_row(res, term, b[[term]] * mean(at[[i]] * mu))
    expect_equal(row$se, sqrt(drop(J %*% V %*% J)), tolerance = 1e-3)
  }
})

test_that("the AME rests on the variance the fit gives its coefficients", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mgcv")
  skip_if_not_installed("glmmTMB")
  d <- slope_data()
  # A correlation of 2, as a fit that did not converge may have: insight gives
  # the nearest variance there is. The AME of a linear model is its
  # coefficient, and so is the standard error.
  tie <- function(V) {
    V[2, 3] <- V[3, 2] <- 2 * sqrt(V[2, 2] * V[3, 3])
    V
  }
  smooth <- mgcv::gam(yi ~ x + z, data = d)
  smooth$Vp <- tie(smooth$Vp)
  mixed <- glmmTMB::glmmTMB(yi ~ x + z, data = d)
  mixed$sdr$cov.fixed <- tie(mixed$sdr$cov.fixed)
  for (fit in list(smooth, mixed)) {
    res <- slope_tab(fit)
    b <- res$b[res$b$term %in% c("x", "z"), ]
    expect_identical(res$ame$term, b$term)
    expect_true(all(b$se > 0))
    expect_equal(res$ame$se, b$se, tolerance = 1e-3)
  }
})

test_that("an AME is differentiated along independent axes", {
  skip_on_cran()
  # Whatever the correlation of two coefficients, their variance on the axes
  # is that of independent ones, and the moves come back to them. With the
  # other held, a coefficient is known to sqrt(1 - r^2) of its standard error.
  V <- function(r) matrix(c(4, 6 * r, 6 * r, 9), 2L)
  axes <- .ame_axes_of(c(1, 1), V(0.99))
  expect_equal(axes$inverse %*% V(0.99) %*% t(axes$inverse), diag(2L))
  expect_equal(axes$held, c(2, 3) * sqrt(1 - 0.99^2))
  # A correlation of 1 leaves an axis without a variance, one of 2 an axis
  # with a negative one: they are moved all the same.
  for (r in c(1, 2)) {
    axes <- .ame_axes_of(c(9, 9), V(r))
    expect_equal(axes$moves %*% axes$inverse, diag(2L))
    expect_equal(axes$own, c(2, 3))
    expect_equal(axes$moves %*% diag(c(1, 1 - r)) %*% t(axes$moves), V(r))
  }
})
