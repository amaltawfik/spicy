# RMST-difference and risk-difference columns of svycoxph() fits: the
# g-computation of the weighted Cox model, its variance by the replicate
# weights of the design.

sx_data <- function(G = 40, m = 10, seed = 12) {
  set.seed(seed)
  g <- rep(seq_len(G), each = m)
  n <- G * m
  z <- rep(stats::rbinom(G, 1, 0.5), each = m)
  x <- stats::rbinom(n, 1, 0.5)
  a <- stats::rnorm(n)
  u <- rep(stats::rnorm(G, 0, 0.6), each = m)
  t <- stats::rexp(n, 0.1 * exp(0.5 * z + 0.5 * x + 0.3 * a + u))
  cens <- stats::runif(n, 2, 16)
  data.frame(
    time = pmin(t, cens),
    status = as.integer(t <= cens),
    z = factor(z),
    x = factor(x),
    a = a,
    psu = g,
    h = (g - 1) %/% 8,
    w = exp(stats::rnorm(n, 0, 0.4))
  )
}

sx_f <- Surv(time, status) ~ z + x + a

# survey evaluates the formula of a replicate design in the data: written
# out here.
sx_rep <- function(design) {
  survey::svycoxph(
    survival::Surv(time, status) ~ z + x + a,
    design
  )
}

sx_rows <- function(fit, ...) {
  tab <- table_regression(
    fit,
    show_columns = c("b", "rmst", "risk_diff"),
    tau = 5,
    at_time = 5,
    ...
  )
  r <- broom::tidy(tab)
  r <- r[r$estimate_type %in% c("rmst", "risk_diff"), ]
  expect_gt(nrow(r), 0L)
  r
}

# The variance of the contrasts by linearization, written by hand: the
# influence values of the coefficients (dfbeta) and of the Breslow
# baseline (Reid 1981; Lin 2000) carried to the standardized curves, then
# the variance of a total under the design. No tied times in these data:
# Breslow and Efron are one.
sx_linearized <- function(design, f, tau, at) {
  d <- design$variables
  w <- stats::weights(design)
  d$.w <- w
  environment(f) <- environment()
  tw <- survival::coxph(f, d, weights = .w, ties = "breslow")
  b <- stats::coef(tw)
  X <- stats::model.matrix(tw)
  tm <- tw$y[, 1L]
  st <- tw$y[, 2L]
  e <- exp(drop(X %*% b))
  W <- sum(w)
  ut <- sort(unique(tm[st == 1]))
  ut <- ut[ut <= max(tau, at)]
  Y <- outer(tm, ut, ">=")
  S0 <- colSums(w * e * Y)
  S1 <- t(X * (w * e)) %*% Y
  dN <- outer(tm, ut, "==") * (st == 1)
  dH <- colSums(w * dN) / S0
  H <- cumsum(dH)
  Db <- as.matrix(stats::residuals(tw, type = "dfbeta", weighted = FALSE))
  dM <- dN - sweep(Y * e, 2L, dH, "*")
  IH <- t(apply(sweep(dM, 2L, S0, "/"), 1L, cumsum)) -
    Db %*% t(apply(sweep(sweep(S1, 2L, S0, "/"), 2L, dH, "*"), 1L, cumsum))
  curve <- function(j, value) {
    Xn <- X
    Xn[, j] <- value
    en <- exp(drop(Xn %*% b))
    ww <- w / W
    S <- exp(-outer(en, H))
    Sb <- colSums(ww * S)
    dB <- -t(Xn * (ww * en)) %*% sweep(S, 2L, H, "*")
    I <- sweep(IH, 2L, -colSums(ww * S * en), "*") +
      Db %*% dB +
      sweep(S, 2L, Sb, "-") / W
    k <- ut <= tau
    last <- max(which(ut <= at))
    wd <- diff(c(ut[k], tau))
    list(
      est = c(ut[1L] + sum(Sb[k] * wd), 1 - Sb[last]),
      I = cbind(drop(I[, k] %*% wd), -I[, last])
    )
  }
  out <- lapply(seq_along(b), function(j) {
    a1 <- X[, j]
    binary <- all(a1 %in% 0:1)
    hi <- curve(j, if (binary) 1 else a1 + 1)
    lo <- curve(j, if (binary) 0 else a1)
    V <- survey::svyrecvar(
      (hi$I - lo$I) * w,
      design$cluster,
      design$strata,
      design$fpc
    )
    data.frame(est = hi$est - lo$est, se = sqrt(diag(V)))
  })
  do.call(rbind, out)
}


test_that("the standard errors are those of the linearized variance", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- sx_data()
  designs <- list(
    clusters = survey::svydesign(~psu, weights = ~w, data = d),
    strata = survey::svydesign(~psu, strata = ~h, weights = ~w, data = d)
  )
  for (nm in names(designs)) {
    des <- designs[[nm]]
    fit <- survey::svycoxph(sx_f, des)
    r <- sx_rows(fit)
    o <- sx_linearized(des, sx_f, 5, 5)
    # Rows: rmst and risk of z, then of x, then of a.
    r <- r[order(match(r$term, c("z1", "x1", "a")), r$estimate_type), ]
    r <- r[c(2, 1, 4, 3, 6, 5), ]
    expect_identical(r$estimate_type, rep(c("rmst", "risk_diff"), 3))
    expect_equal(r$estimate, o$est, tolerance = 1e-6, info = nm)
    # The jackknife of 40 clusters against the linearization: they agree
    # to first order, and differ by the next one.
    expect_lt(max(abs(r$std.error / o$se - 1)), 0.1)
    expect_equal(unique(r$df), survey::degf(des))
  }
})


test_that("without clusters and weights, the estimates are those of coxph", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- sx_data(12, 10)
  d$a[c(3, 40)] <- NA
  des <- survey::svydesign(~1, weights = ~1, data = d)
  forms <- list(
    survival::Surv(time, status) ~ z + x + a,
    survival::Surv(time, status) ~ z + x * a,
    survival::Surv(time, status) ~ x + a + strata(z)
  )
  for (f in forms) {
    r <- sx_rows(survey::svycoxph(f, des))
    p <- sx_rows(survival::coxph(f, d), boot_n = 5)
    expect_identical(r$term, p$term)
    expect_equal(r$estimate, p$estimate, tolerance = 1e-6)
    expect_true(all(r$std.error > 0))
  }
})


test_that("the variance is survey's own over the replicates of the design", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- sx_data(16, 12)
  # Two sampling units per stratum, for the balanced replicates.
  d$h <- (d$psu - 1) %/% 2
  des <- survey::svydesign(~psu, strata = ~h, weights = ~w, data = d)
  # The estimator, given to survey as a function of the weights.
  theta <- function(w, data) {
    k <- w > 0
    data <- data[k, ]
    data$.w <- w[k]
    environment(sx_f) <- environment()
    m <- survival::coxph(sx_f, data, weights = .w)
    S <- function(level) {
      nd <- data
      nd$z <- factor(level, levels = c("0", "1"))
      s <- summary(survival::survfit(m, newdata = nd), times = 5)$surv
      sum(data$.w * s) / sum(data$.w)
    }
    S("0") - S("1")
  }
  plans <- list(
    survey::as.svrepdesign(des),
    survey::as.svrepdesign(des, type = "BRR", compress = FALSE)
  )
  for (rd in plans) {
    ref <- survey::withReplicates(rd, theta)
    r <- sx_rows(sx_rep(rd))
    r <- r[r$term == "z1" & r$estimate_type == "risk_diff", ]
    expect_equal(r$estimate, as.numeric(ref)[1L], tolerance = 1e-6)
    expect_equal(
      r$std.error,
      sqrt(as.numeric(attr(ref, "var"))),
      tolerance = 1e-4
    )
  }
  # A design without replicates gets those of as.svrepdesign().
  a <- sx_rows(survey::svycoxph(sx_f, des))
  b <- sx_rows(sx_rep(plans[[1L]]))
  expect_equal(a$std.error, b$std.error, tolerance = 1e-6)
})


test_that("the note names the replication, one refit per sampling unit", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  d <- sx_data(20, 8)
  fit <- survey::svycoxph(
    sx_f,
    survey::svydesign(~psu, weights = ~w, data = d)
  )
  note <- function(boot_n, ...) {
    out <- capture.output(print(table_regression(
      fit,
      show_columns = c("b", "risk_diff"),
      at_time = 5,
      boot_n = boot_n,
      ...
    )))
    gsub("[[:space:]]+", " ", paste(out, collapse = " "))
  }
  expect_match(
    note(20),
    "SEs from replicate weights of the survey design (JK1, 20 replicates)",
    fixed = TRUE
  )
  expect_error(
    note(19),
    "a design with 20 primary sampling units, more than `boot_n` (19).",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  expect_match(
    withr::with_options(list(spicy.language = "fr"), note(20)),
    "du plan de sondage (JK1, 20 r\u00e9plications)",
    fixed = TRUE
  )
  st <- survey::svycoxph(
    survival::Surv(time, status) ~ x + strata(z),
    survey::svydesign(~psu, weights = ~w, data = d)
  )
  fit <- st
  expect_match(note(20), "(within-stratum baselines), SEs from", fixed = TRUE)
})


test_that("the columns of a svycoxph refuse a design without replicates", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  d <- sx_data(12, 10)
  des <- survey::svydesign(~psu, weights = ~w, data = d)
  ask <- function(m) {
    table_regression(m, show_columns = c("b", "risk_diff"), at_time = 5)
  }
  refused <- function(m, msg, class = "spicy_unsupported") {
    expect_error(ask(m), msg, fixed = TRUE, class = class)
  }
  pop <- c("(Intercept)" = 300, x1 = 140)
  cal <- survey::calibrate(des, ~x, pop)
  refused(survey::svycoxph(sx_f, cal), "a calibrated or post-stratified design")
  # The way the message gives.
  rcal <- survey::calibrate(survey::as.svrepdesign(des), ~x, pop)
  expect_s3_class(ask(sx_rep(rcal)), "spicy_regression_table")
  # A single primary sampling unit in a stratum.
  d$h[d$psu == 12] <- 9
  lonely <- survey::svydesign(~psu, strata = ~h, weights = ~w, data = d)
  fit <- withr::with_options(
    list(survey.lonely.psu = "certainty"),
    survey::svycoxph(sx_f, lonely)
  )
  refused(fit, "a design that cannot be replicated")
  # Designs survey has no replicate weights for, by their class.
  fit <- survey::svycoxph(sx_f, des)
  other <- fit
  class(other$survey.design) <- "pps"
  refused(other, "a design with unequal probabilities given by `pps`")
  class(other$survey.design) <- "twophase2"
  refused(other, "a two-phase design")
  # A fit and a design that no longer go together.
  other <- fit
  other$linear.predictors <- 2 * fit$linear.predictors
  refused(other, "does not have the linear predictors", "spicy_invalid_input")
  other <- fit
  other$survey.design <- des[-(1:3), ]
  refused(other, "are not those of the fit", "spicy_invalid_input")
  # A level observed in one sampling unit: no estimate without it.
  d$k <- factor(ifelse(d$psu == 1, "only", "rest"), levels = c("rest", "only"))
  fit <- survey::svycoxph(
    survival::Surv(time, status) ~ k + a,
    survey::svydesign(~psu, weights = ~w, data = d)
  )
  refused(fit, "1 of 12 replicates failed.", "spicy_resampling_failed")
})


test_that("a bootstrap design loses its failed replicates, a jackknife none", {
  skip_on_cran()
  skip_if_not_installed("survey")
  reps <- cbind(c(1, 3, NA, 2), c(0, 1, 5, 2))
  des <- list(bootstrap = TRUE, scale = 1 / 4, rscales = rep(1, 4), mse = FALSE)
  ok <- c(1, 2, 4)
  expect_equal(
    .estimand_design_se(reps, des, c(2, 1), "M1"),
    sqrt(c(sum((reps[ok, 1] - 2)^2), sum((reps[ok, 2] - 1)^2)) / 3)
  )
  expect_identical(
    .estimand_design_se(reps[3, , drop = FALSE], des, c(2, 1), "M1"),
    c(NA_real_, NA_real_)
  )
  des$bootstrap <- FALSE
  expect_error(
    .estimand_design_se(reps, des, c(2, 1), "M1"),
    "1 of 4 replicates failed.",
    fixed = TRUE,
    class = "spicy_resampling_failed"
  )
})
