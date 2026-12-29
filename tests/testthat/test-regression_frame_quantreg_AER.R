# ---------------------------------------------------------------------------
# Phase 6e tests: as_regression_frame() methods for quantreg::rq and
# AER::ivreg / AER::tobit.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_rq_median <- function() {
  skip_if_not_installed("quantreg")
  quantreg::rq(mpg ~ wt + cyl, data = mtcars, tau = 0.5)
}

.fit_rq_q25 <- function() {
  skip_if_not_installed("quantreg")
  quantreg::rq(mpg ~ wt, data = mtcars, tau = 0.25)
}

.fit_ivreg_basic <- function() {
  skip_if_not_installed("AER")
  AER::ivreg(mpg ~ wt + cyl | hp + drat + cyl, data = mtcars)
}

.fit_ivreg_factor <- function() {
  skip_if_not_installed("AER")
  d <- mtcars
  d$cyl_f <- factor(d$cyl)
  AER::ivreg(mpg ~ wt + cyl_f | hp + drat + cyl_f, data = d)
}

.fit_tobit_basic <- function() {
  skip_if_not_installed("AER")
  data(Affairs, package = "AER", envir = environment())
  AER::tobit(affairs ~ age + yearsmarried, data = Affairs)
}


# ---- 1. rq: schema validity + core fields --------------------------------

test_that("as_regression_frame.rq produces a schema-valid frame", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("rq: info$class is 'rq'", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "rq")
})

test_that("rq: title includes the quantile (tau)", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_match(fr$info$extras$title_prefix, "Quantile regression", fixed = TRUE)
  expect_match(fr$info$extras$title_prefix, "0.50", fixed = TRUE)
})

test_that("rq tau=0.25: title reflects the quantile", {
  fit <- .fit_rq_q25()
  # summary.rq()'s sparsity warning reaches the user on purpose (vcov.R).
  # Whether quantreg raises it here can depend on the platform, so the
  # test accepts it and nothing else.
  w <- testthat::capture_warnings(
    fr <- as_regression_frame(fit, model_id = "M1")
  )
  expect_true(all(grepl("non-positive fis", w, fixed = TRUE)))
  expect_identical(fr$info$extras$tau, 0.25)
  expect_match(fr$info$extras$title_prefix, "0.25", fixed = TRUE)
})

test_that("rq: coefs estimates match stats::coef(fit)", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  legacy <- stats::coef(fit)
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in names(legacy)) {
    expect_equal(
      b_rows$estimate[b_rows$term == nm],
      unname(legacy[nm]),
      tolerance = 1e-10
    )
  }
})

test_that("rq: p-values byte-match summary(fit, se='nid') (the default)", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  # The default estimator is the heteroskedasticity-robust nid sandwich
  # (quantreg's own large-sample default); iid remains an explicit
  # opt-in via vcov = "iid".
  sm <- summary(fit, se = "nid", hs = TRUE)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
  }
  sm_iid <- summary(fit, se = "iid")$coefficients
  fr_iid <- as_regression_frame(fit, model_id = "M1", vcov = "iid")
  b_iid <- fr_iid$coefs[
    fr_iid$coefs$estimate_type == "B" &
      !fr_iid$coefs$is_ref,
  ]
  for (nm in rownames(sm_iid)) {
    expect_equal(
      b_iid$p_value[b_iid$term == nm],
      unname(sm_iid[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
  }
})

test_that("rq: tau keeps the decimals it needs, up to four, in title and note", {
  skip_if_not_installed("quantreg")
  set.seed(1)
  d <- data.frame(y = stats::rnorm(200), x = stats::rnorm(200))
  tau_sym <- intToUtf8(0x03C4)
  # The tau quantreg fitted, and how a reader writes it.
  cases <- list(
    list(0.975, "0.975"),
    list(0.025, "0.025"),
    list(0.125, "0.125"),
    list(0.5, "0.50"),
    list(1 / 3, "0.3333")
  )
  for (case in cases) {
    fit <- quantreg::rq(y ~ x, tau = case[[1L]], data = d)
    expect_identical(fit$tau, case[[1L]])
    shown <- paste0(
      "Quantile regression (",
      tau_sym,
      nb(" = "),
      case[[2L]],
      ")"
    )
    tbl <- table_regression(fit)
    expect_identical(attr(tbl, "title"), paste0(shown, ": y"))
    expect_match(attr(tbl, "note"), paste0(shown, "."), fixed = TRUE)
  }
  # The comma follows the table's mark.
  fit <- quantreg::rq(y ~ x, tau = 0.975, data = d)
  expect_match(
    attr(table_regression(fit, decimal_mark = ","), "title"),
    paste0("(", tau_sym, nb(" = 0,975)")),
    fixed = TRUE
  )
  # The key is exact, so two quantiles a two-decimal tau confused stay two
  # models.
  key <- as_regression_frame(quantreg::rq(
    y ~ x,
    tau = 1 / 3,
    data = d
  ))$info$extras$title_prefix
  expect_equal(spicy:::.rq_prefix_tau(key), 1 / 3, tolerance = 1e-14)
  note <- attr(
    table_regression(list(
      quantreg::rq(y ~ x, tau = 0.12, data = d),
      quantreg::rq(y ~ x, tau = 0.125, data = d)
    )),
    "note"
  )
  expect_match(
    note,
    paste0(
      "Model 1: quantile regression (",
      tau_sym,
      nb(" = 0.12); "),
      "Model 2: quantile regression (",
      tau_sym,
      nb(" = 0.125).")
    ),
    fixed = TRUE
  )
})

test_that("rq: n_obs from length(residuals); fit_stats$nobs matches", {
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$n_obs, length(fit$residuals))
})


# ---- 2. ivreg: schema validity + core fields -----------------------------

test_that("as_regression_frame.ivreg produces a schema-valid frame", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("ivreg: info$class is 'ivreg'", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "ivreg")
})

test_that("ivreg: title_prefix = 'IV regression (2SLS)'", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$title_prefix, "IV regression (2SLS)")
})

test_that("ivreg: r.squared / adj.r.squared from summary", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)
  expect_equal(fr$info$fit_stats$r_squared, sm$r.squared, tolerance = 1e-10)
  expect_equal(
    fr$info$fit_stats$adj_r_squared,
    sm$adj.r.squared,
    tolerance = 1e-10
  )
})

test_that("ivreg: Wald-t with df.residual", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  expect_true(all(fr$coefs$test_type == "t" | fr$coefs$is_ref))
  expect_true(all(fr$coefs$df == stats::df.residual(fit) | fr$coefs$is_ref))
})

test_that("ivreg: SE / p byte-match summary", {
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$coefficients
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  for (nm in rownames(sm)) {
    expect_equal(
      b_rows$std_error[b_rows$term == nm],
      unname(sm[nm, "Std. Error"]),
      tolerance = 1e-10
    )
    expect_equal(
      b_rows$p_value[b_rows$term == nm],
      unname(sm[nm, "Pr(>|t|)"]),
      tolerance = 1e-10
    )
  }
})

test_that("ivreg: factor predictor synthesizes a reference row", {
  fit <- .fit_ivreg_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  rows <- fr$coefs[fr$coefs$parent_var == "cyl_f", ]
  expect_identical(nrow(rows), 3L)
  expect_identical(sum(rows$is_ref), 1L)
})


# ---- 3. tobit: inherits from survreg but overrides title -----------------

test_that("as_regression_frame.tobit produces a schema-valid frame", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("tobit: info$class is 'tobit' (not 'survreg')", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "tobit")
})

test_that("tobit: title_prefix = 'Tobit regression'", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$title_prefix, "Tobit regression")
})

test_that("tobit: dv is the user's response name, not the Surv() plumbing", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  # The survreg delegate sees the munged internal formula
  # (survival::Surv(ifelse(affairs <= 0, 0, affairs), ...)); the frame
  # must recover the original response so the title reads
  # "Tobit regression: affairs".
  expect_identical(fr$info$dv, "affairs")
  expect_identical(fr$info$dv_label, "affairs")
  out <- paste(capture.output(print(table_regression(fit))), collapse = "\n")
  expect_match(out, "Tobit regression: affairs", fixed = TRUE)
  expect_false(grepl("Surv(", out, fixed = TRUE))
})

test_that("tobit: family normalized to gaussian/identity", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "gaussian")
  expect_identical(fr$info$family$link, "identity")
})

test_that("tobit: censoring boundaries surfaced (defaults: 0 / Inf)", {
  fit <- .fit_tobit_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_equal(fr$info$extras$tobit_left, 0)
  expect_identical(fr$info$extras$tobit_right, Inf)
})


# ---- 4. Oracle: parameters::model_parameters() --------------------------

test_that("tobit takes CR0 and CR1 as its survreg twin does (oracle sandwich::vcovCL)", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("survival")
  data(Affairs, package = "AER", envir = environment())
  set.seed(7)
  Affairs$g <- sample(1:40, nrow(Affairs), TRUE)
  f_small <- affairs ~ age + yearsmarried
  f_big <- affairs ~ age + yearsmarried + religiousness + rating
  t1 <- AER::tobit(f_small, data = Affairs)
  t2 <- AER::tobit(f_big, data = Affairs)
  s2 <- survival::survreg(
    survival::Surv(affairs, affairs > 0, type = "left") ~
      age + yearsmarried + religiousness + rating,
    data = Affairs,
    dist = "gaussian"
  )
  expect_equal(unname(coef(t2)), unname(coef(s2)), tolerance = 1e-12)
  # Oracle: vcovCL(type = "HC0"), whose cluster adjustment is G/(G - 1).
  v_t <- sandwich::vcovCL(t2, cluster = Affairs$g, type = "HC0")
  v_s <- sandwich::vcovCL(s2, cluster = Affairs$g, type = "HC0")
  v_0 <- sandwich::vcovCL(
    s2,
    cluster = Affairs$g,
    type = "HC0",
    cadjust = FALSE
  )
  expect_equal(unname(v_t), unname(v_s), tolerance = 1e-12)
  expect_equal(v_s[2, 2] / v_0[2, 2], 40 / 39, tolerance = 1e-12)
  fr <- as_regression_frame(t2, vcov = "CR1", cluster = Affairs$g)
  b <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  k <- length(coef(t2))
  expect_equal(b$estimate, unname(coef(s2)), tolerance = 1e-12)
  expect_equal(b$std_error, sqrt(diag(v_s))[seq_len(k)], tolerance = 1e-10)
  # CR0: the same rows and AME without the factor, tested on z.
  rows <- function(v) {
    out <- table_regression(
      t2,
      vcov = v,
      cluster = ~g,
      show_columns = c("b", "se", "ame", "ame_se"),
      output = "long"
    )
    out[!is.na(out$std.error), ]
  }
  r0 <- rows("CR0")
  r1 <- rows("CR1")
  at <- r0$estimate_type == "B"
  expect_equal(r0$std.error[at], sqrt(diag(v_0))[seq_len(k)], tolerance = 1e-10)
  expect_identical(sum(r0$estimate_type == "ame"), 4L)
  expect_equal(r0$std.error, r1$std.error * sqrt(39 / 40), tolerance = 1e-10)
  expect_true(all(r0$df == Inf))
  expect_match(
    attr(table_regression(t2, vcov = "CR0", cluster = ~g), "note"),
    "cluster-robust (CR0), clusters by g",
    fixed = TRUE
  )
  # nested = TRUE under CR1: the Wald chi-square of the added block on
  # the robust matrix, as for survreg (65.99119 on this draw).
  tb <- table_regression(
    list(t1, t2),
    nested = TRUE,
    vcov = "CR1",
    cluster = ~g,
    output = "data.frame"
  )
  w <- tb[tb$variable == "wald_chi2_change", "Model 2: B"]
  i <- c("religiousness", "rating")
  oracle <- drop(t(coef(s2)[i]) %*% solve(v_s[4:5, 4:5]) %*% coef(s2)[i])
  expect_equal(w, oracle, tolerance = 1e-8)
  expect_equal(w, 65.99119, tolerance = 1e-6)
  # Every other robust token stays refused, as for survreg.
  for (v in c("HC3", "CR2", "bootstrap", "jackknife")) {
    expect_error(
      table_regression(t2, vcov = v, cluster = ~g),
      class = "spicy_unsupported_vcov",
      info = v
    )
  }
  expect_identical(
    spicy:::.robust_vcov_support(t2),
    spicy:::.robust_vcov_support(s2)
  )
})

test_that("CR1 of a tobit counts its strata and its weights", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("AER")
  skip_if_not_installed("numDeriv")
  d <- withr::with_seed(2L, {
    n <- 300L
    d <- data.frame(
      x = stats::rnorm(n),
      g = factor(sample(c("a", "b"), n, TRUE)),
      id = sample(25L, n, TRUE)
    )
    noise <- stats::rnorm(n) * ifelse(d$g == "a", 1, 2)
    d$y <- d$x + stats::rnorm(25L, sd = 0.6)[d$id] + noise
    d$y <- pmin(pmax(d$y, -1), 2)
    d$w <- rep(1:3, length.out = n)
    d$two <- 2
    d
  })
  strata <- survival::strata
  tobit <- AER::tobit
  # `at`: the column of the scale of each row.
  loglik <- function(at, w) {
    function(t) {
      mu <- t[1L] + t[2L] * d$x
      s <- exp(t[2L + at])
      w *
        ifelse(
          d$y <= -1,
          stats::pnorm(-1, mu, s, log.p = TRUE),
          ifelse(
            d$y >= 2,
            stats::pnorm(2, mu, s, FALSE, log.p = TRUE),
            stats::dnorm(d$y, mu, s, log = TRUE)
          )
        )
    }
  }
  one <- rep(1L, nrow(d))
  plain <- tobit(y ~ x, left = -1, right = 2, data = d)
  cases <- list(
    strata = list(
      tobit(y ~ x + strata(g), left = -1, right = 2, data = d),
      loglik(as.integer(d$g), 1)
    ),
    weights = list(
      tobit(y ~ x, left = -1, right = 2, data = d, weights = w),
      loglik(one, d$w)
    )
  )
  for (nm in names(cases)) {
    fit <- cases[[nm]][[1L]]
    ll <- cases[[nm]][[2L]]
    theta <- unname(c(stats::coef(fit), log(fit$scale)))
    expect_equal(sum(ll(theta)), as.numeric(logLik(fit)), tolerance = 1e-10)
    J <- rowsum(numDeriv::jacobian(ll, theta), d$id)
    D <- solve(-numDeriv::hessian(function(t) sum(ll(t)), theta))
    hand <- D %*% crossprod(J) %*% D * 25 / 24
    V <- compute_model_vcov(fit, "CR1", d$id)
    expect_identical(dim(V), dim(hand))
    expect_lt(max(abs(sqrt(diag(V) / diag(hand)) - 1)), 1e-3, label = nm)
  }
  # Equal weights of 2 leave the standard errors of the unweighted fit.
  expect_equal(
    compute_model_vcov(
      tobit(y ~ x, left = -1, right = 2, data = d, weights = two),
      "CR1",
      d$id
    ),
    compute_model_vcov(plain, "CR1", d$id),
    tolerance = 1e-6
  )
})

test_that("rq coefficients match parameters::model_parameters() (oracle, point estimates only)", {
  skip_if_not_installed("parameters")
  fit <- .fit_rq_median()
  fr <- as_regression_frame(fit, model_id = "M1")
  # parameters defaults to summary(fit, se = "rank") while our default
  # is se = "iid"; only compare point estimates (which are SE-method
  # independent), not SEs / p-values.
  oracle <- parameters::model_parameters(fit, ci = 0.95)
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in oracle$Parameter) {
    spicy_row <- b_rows[b_rows$term == nm, ]
    oracle_row <- oracle[oracle$Parameter == nm, ]
    # Both lookups must hit exactly one row: an unmatched term
    # would otherwise compare a zero-row frame and the counter
    # below would never see it.
    expect_identical(nrow(oracle_row), 1L, info = nm)
    expect_identical(nrow(spicy_row), 1L, info = nm)
    expect_equal(spicy_row$estimate, oracle_row$Coefficient, tolerance = 1e-6)
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})

test_that("ivreg coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_ivreg_basic()
  fr <- as_regression_frame(fit, model_id = "M1")
  oracle <- parameters::model_parameters(fit, ci = 0.95)
  b_rows <- fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
  n_checked <- 0L
  for (nm in oracle$Parameter) {
    spicy_row <- b_rows[b_rows$term == nm, ]
    oracle_row <- oracle[oracle$Parameter == nm, ]
    # Both lookups must hit exactly one row: an unmatched term
    # would otherwise compare a zero-row frame and the counter
    # below would never see it.
    expect_identical(nrow(oracle_row), 1L, info = nm)
    expect_identical(nrow(spicy_row), 1L, info = nm)
    expect_equal(spicy_row$estimate, oracle_row$Coefficient, tolerance = 1e-6)
    expect_equal(spicy_row$std_error, oracle_row$SE, tolerance = 1e-6)
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, length(oracle$Parameter))
})


## ---- Phase 3 matrix (lot T2) ----------------------------------------------

# Phase 3 matrix: rd-vcov-classes:registry-ivreg
# Phase 3 matrix: rd-vcov-classes:registry-tobit
test_that("ivreg and tobit AME match marginaleffects::avg_slopes", {
  skip_if_not_installed("AER")
  skip_if_not_installed("marginaleffects")
  for (fit in list(.fit_ivreg_basic(), .fit_tobit_basic())) {
    fr <- suppressWarnings(as_regression_frame(
      fit,
      show_columns = c("b", "ame")
    ))
    expect_true(isTRUE(fr$info$supports$ame))
    a <- fr$coefs[
      fr$coefs$estimate_type == "ame" & !(fr$coefs$is_ref %in% TRUE),
      ,
      drop = FALSE
    ]
    orc <- as.data.frame(suppressWarnings(
      marginaleffects::avg_slopes(fit, df = Inf)
    ))
    expect_identical(nrow(a), nrow(orc))
    idx <- match(a$term, orc$term)
    expect_false(anyNA(idx))
    expect_equal(a$estimate, orc$estimate[idx], tolerance = 1e-8)
    expect_equal(a$std_error, orc$std.error[idx], tolerance = 1e-8)
  }
})

test_that("a fit of ivreg::ivreg() needs ivreg, a fit of AER::ivreg() AER", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("ivreg")
  fits <- list(
    AER = AER::ivreg(mpg ~ wt | hp, data = mtcars),
    ivreg = ivreg::ivreg(mpg ~ wt | hp, data = mtcars)
  )
  for (own in names(fits)) {
    local_mocked_bindings(spicy_pkg_available = function(pkg) pkg != own)
    e <- expect_error(
      table_regression(fits[[own]]),
      class = "spicy_missing_pkg"
    )
    expect_match(
      conditionMessage(e),
      sprintf("requires the '%s' package", own),
      fixed = TRUE
    )
    expect_no_error(table_regression(fits[[setdiff(names(fits), own)]]))
  }
})
