# ---------------------------------------------------------------------------
# Rows of prior weight 0 that the engine counts: the fit is refused.
#
# For a few classes the engine does not leave a row of prior weight 0 out:
# its estimates, or its counts, are not those of the same model refitted
# without these rows, and spicy cannot give the table of that model. The
# fit is refused at the entry of the frame (class spicy_unsupported), with
# the cause and the remedy. Decision record:
# dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md.
#
# Each refusal has its sentinel, a test on the engine alone that measures
# that the fit with these rows still differs from the fit without them.
# The day a sentinel fails, the engine leaves these rows out: lift the
# refusal and move the class to the "equal" case of
# test-rows_zero_weights_counts.R.
# ---------------------------------------------------------------------------

# MASS::birthwt, 189 rows sorted by cluster, weights 1 to 3, 8 rows of
# weight 0 and every row of cluster 40 at weight 0: 12 rows of weight 0,
# 177 observations, one level of `id` whose rows all weigh 0.
.zwe_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  d$id <- rep(1:40, length.out = nrow(d))
  d <- d[order(d$id), ]
  rownames(d) <- NULL
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  d$w[d$id == 40] <- 0
  d$lwt10 <- d$lwt / 10
  d$bwk <- d$bwt / 1000
  d
}

# The same data with the 8 scattered rows of weight 0 only: every level of
# `id` keeps a row of positive weight.
.zwe_scattered <- function() {
  d <- .zwe_data()
  d$w[d$id == 40] <- 1
  d
}

.zwe_drop <- function(d) {
  out <- d[d$w > 0, ]
  rownames(out) <- NULL
  out
}

# The warnings and messages of the engine are muffled (rows of weight 0,
# singular fit, non-convergence). Those of spicy are not: a test that
# expects one names it.
.zwe_quiet <- function(expr) {
  withCallingHandlers(
    expr,
    warning = function(w) {
      if (!inherits(w, "spicy_warning")) {
        invokeRestart("muffleWarning")
      }
    },
    message = function(m) {
      if (!inherits(m, "spicy_info")) {
        invokeRestart("muffleMessage")
      }
    }
  )
}

# The frame and the long table of a fit, the warnings of the engine
# muffled and those of spicy recorded by class, so that two fits can be
# held to the same ones.
.zwe_tables <- function(fit) {
  spicy_cls <- character(0)
  out <- withCallingHandlers(
    list(
      frame = as_regression_frame(fit),
      long = as.data.frame(table_regression(fit, output = "long"))
    ),
    warning = function(w) {
      if (inherits(w, "spicy_warning")) {
        spicy_cls <<- c(spicy_cls, class(w)[1L])
      }
      invokeRestart("muffleWarning")
    }
  )
  c(out, list(warn_class = spicy_cls))
}

# The largest relative difference of the estimates of two fits (the fixed
# effects of a mixed fit).
.zwe_gap <- function(a, b) {
  cf <- function(f) {
    if (inherits(f, "merMod")) lme4::fixef(f) else unlist(stats::coef(f))
  }
  max(abs(cf(a) - cf(b)) / pmax(abs(cf(b)), 1e-8))
}

# The refusal of `fit`, from the frame and from the table: its class, its
# title and its cause, and no other condition of spicy before it.
.zwe_expect_refused <- function(fit, title, cause) {
  for (f in list(as_regression_frame, table_regression)) {
    seen <- character(0)
    err <- withCallingHandlers(
      tryCatch(f(fit), error = function(e) e),
      warning = function(w) {
        if (inherits(w, "spicy_warning")) {
          seen <<- c(seen, class(w)[1L])
        }
        invokeRestart("muffleWarning")
      },
      message = function(m) invokeRestart("muffleMessage")
    )
    expect_s3_class(err, "spicy_unsupported")
    msg <- conditionMessage(err)
    expect_match(msg, title, fixed = TRUE)
    expect_match(msg, cause, fixed = TRUE)
    expect_identical(seen, character(0))
  }
  invisible(msg)
}

.zwe_engine_remedy <- "Drop the rows of weight 0 from the data and refit the model."

# A sentinel measures the engine. While the engine still counts the rows
# of weight 0, it checks so; the day it no longer does, the test is
# skipped with what to do, and never fails for a change of the package.
.zwe_sentinel <- function(still_counts, engine, refusal) {
  if (!isTRUE(still_counts)) {
    skip(sprintf(
      "%s now leaves the rows of weight 0 out: lift %s and move the class to the \"equal\" case of test-rows_zero_weights_counts.R.",
      engine,
      refusal
    ))
  }
  expect_true(still_counts)
}

# Every number of the frames and of the long tables of two fits, and the
# same warnings of spicy on both sides. The estimates to `tol`, the
# columns of inference (SE, statistic, p, interval, df) to 1e-3: two fits
# of an optimizer stop 1e-6 apart off Windows, and their inference
# follows to 5e-4.
.zwe_expect_same <- function(fZ, fD, tol = 1e-6) {
  inf_tol <- max(tol, 1e-3)
  tz <- .zwe_tables(fZ)
  td <- .zwe_tables(fD)
  a <- tz$frame
  b <- td$frame
  expect_identical(a$coefs$term, b$coefs$term)
  num <- names(a$coefs)[vapply(a$coefs, is.numeric, logical(1))]
  for (col in num) {
    expect_equal(
      a$coefs[[col]],
      b$coefs[[col]],
      tolerance = if (col == "estimate") tol else inf_tol,
      info = col
    )
  }
  fa <- unlist(a$info$fit_stats)
  fb <- unlist(b$info$fit_stats)
  keep <- intersect(names(fa), names(fb))
  keep <- keep[vapply(fb[keep], is.numeric, logical(1))]
  expect_equal(fa[keep], fb[keep], tolerance = tol)
  expect_identical(as.integer(a$info$n_obs), as.integer(b$info$n_obs))
  expect_identical(
    lapply(a$info$n_groups, as.integer),
    lapply(b$info$n_groups, as.integer)
  )
  la <- tz$long
  lb <- td$long
  expect_identical(dim(la), dim(lb))
  num <- names(la)[vapply(la, is.numeric, logical(1))]
  for (col in num) {
    expect_equal(
      la[[col]],
      lb[[col]],
      tolerance = if (col == "estimate") tol else inf_tol,
      info = col
    )
  }
  expect_identical(sort(tz$warn_class), sort(td$warn_class))
  invisible(list(a = a, b = b))
}

# ---- lmer --------------------------------------------------------------------

test_that("lmer with zero weights: refused before the non-convergence warning", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_data()
  f <- function(x) {
    lme4::lmer(bwt ~ age + lwt10 + (1 | id), data = x, weights = w)
  }
  fZ <- .zwe_quiet(f(d))
  # The only message was a spicy_nonconvergence warning, whose remedy
  # (another optimizer) does not help: the refusal comes first.
  .zwe_expect_refused(
    fZ,
    "An `lmerMod` fit with zero weights is not supported.",
    paste0(
      "12 row(s) have a prior weight of 0, and the fit counts them: its ",
      "log-likelihood is infinite, and its estimates are not those of the ",
      "model without these rows."
    )
  )
  expect_match(
    conditionMessage(tryCatch(as_regression_frame(fZ), error = identity)),
    .zwe_engine_remedy,
    fixed = TRUE
  )
  # The remedy: the fit without these rows is tabulated.
  fD <- .zwe_quiet(f(.zwe_drop(d)))
  expect_identical(
    .zwe_quiet(as_regression_frame(fD))$info$n_obs,
    177L
  )
  skip_if_not_installed("lmerTest")
  fT <- .zwe_quiet(lmerTest::lmer(
    bwt ~ age + lwt10 + (1 | id),
    data = d,
    weights = w
  ))
  .zwe_expect_refused(
    fT,
    "An `lmerMod` fit with zero weights is not supported.",
    "its log-likelihood is infinite"
  )
})

test_that("lmer without a weight of 0 is tabulated as before", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  ss <- lme4::sleepstudy
  m0 <- lme4::lmer(Reaction ~ Days + (Days | Subject), ss)
  fr <- .zwe_quiet(as_regression_frame(m0))
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  expect_equal(b$estimate, unname(lme4::fixef(m0)), tolerance = 1e-12)
  expect_identical(fr$info$n_obs, 180L)
  ss$w <- rep(c(1, 2, 0.5), length.out = nrow(ss))
  m1 <- lme4::lmer(Reaction ~ Days + (Days | Subject), ss, weights = w)
  fr <- .zwe_quiet(as_regression_frame(m1))
  b <- fr$coefs[fr$coefs$estimate_type == "B", ]
  expect_equal(b$estimate, unname(lme4::fixef(m1)), tolerance = 1e-12)
  expect_identical(fr$info$n_obs, 180L)
})

test_that("lmer sentinel: lme4 counts the rows of weight 0", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_data()
  f <- function(x) {
    lme4::lmer(bwt ~ age + lwt10 + (1 | id), data = x, weights = w)
  }
  fZ <- .zwe_quiet(f(d))
  fD <- .zwe_quiet(f(.zwe_drop(d)))
  # lme4 2.1.0, 2026-12-18: logLik -Inf against -1412.616, nobs 189
  # against 177, fixed effects 0.353 apart (largest relative difference).
  .zwe_sentinel(
    identical(as.numeric(stats::logLik(fZ)), -Inf) && .zwe_gap(fZ, fD) > 0.01,
    "lme4",
    ".refuse_lmer_zero_weights()"
  )
})

# ---- glmer -------------------------------------------------------------------

# The glmer fits refused, with the cause of each and its sentinel: the
# fixed effects of the fit with the rows of weight 0 against those of the
# fit without them, lme4 2.1.0, 2026-12-18 (largest relative difference).
.zwe_glmer_refused <- list(
  list(
    name = "gaussian with a log link",
    data = .zwe_scattered,
    n0 = 8L,
    fit = function(x) {
      lme4::glmer(
        bwk ~ age + smoke + lwt10 + (1 | id),
        family = gaussian("log"),
        data = x,
        weights = w
      )
    },
    # logLik -Inf against -204.375; fixed effects 0.454 apart.
    why = "its log-likelihood is infinite",
    gap = 0.01
  ),
  list(
    name = "Gamma with a level of weight 0",
    data = .zwe_data,
    n0 = 12L,
    fit = function(x) {
      lme4::glmer(
        bwk ~ age + smoke + lwt10 + (1 | id),
        family = Gamma("log"),
        data = x,
        weights = w
      )
    },
    # logLik -401.935 against -401.952; fixed effects 1.74e-3 apart.
    why = "the Gamma family keeps the random effects of 1 level(s) of `id` whose rows all weigh 0",
    gap = 1e-4
  ),
  list(
    name = "inverse Gaussian with a level of weight 0",
    data = .zwe_data,
    n0 = 12L,
    fit = function(x) {
      lme4::glmer(
        bwk ~ age + smoke + lwt10 + (1 | id),
        family = inverse.gaussian("log"),
        data = x,
        weights = w
      )
    },
    # logLik -430.772 against -430.780; fixed effects 3.64e-3 apart.
    why = "the inverse.gaussian family keeps the random effects of 1 level(s) of `id` whose rows all weigh 0",
    gap = 1e-4
  )
)

for (.zwe_case in .zwe_glmer_refused) {
  local({
    cs <- .zwe_case
    test_that(sprintf("glmer with zero weights refused: %s", cs$name), {
      skip_on_cran()
      skip_if_not_installed("lme4")
      d <- cs$data()
      fZ <- .zwe_quiet(cs$fit(d))
      .zwe_expect_refused(
        fZ,
        "A `glmerMod` fit with zero weights is not supported.",
        sprintf(
          "%d row(s) have a prior weight of 0, and the fit counts them: %s, and its estimates are not those of the model without these rows.",
          cs$n0,
          cs$why
        )
      )
      fD <- .zwe_quiet(cs$fit(.zwe_drop(d)))
      expect_s3_class(
        .zwe_quiet(as_regression_frame(fD)),
        "spicy_regression_frame"
      )
      # Sentinel.
      .zwe_sentinel(
        .zwe_gap(fZ, fD) > cs$gap,
        "lme4",
        "this case of .refuse_glmer_zero_weights()"
      )
    })
  })
}

test_that("a weighted negative binomial glmer is refused, with or without a weight of 0", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_scattered()
  nb2 <- function(x) {
    lme4::glmer(
      ftv ~ age + lwt10 + (1 | id),
      family = MASS::negative.binomial(2),
      data = x,
      weights = w
    )
  }
  title <- "A weighted negative binomial `glmerMod` fit is not supported."
  cause <- paste0(
    "Its log-likelihood weights only one of its terms: the fit is not ",
    "that of the weighted model."
  )
  # Theta fixed: rows of weight 0, then weights all positive.
  for (x in list(d, .zwe_drop(d))) {
    msg <- .zwe_expect_refused(.zwe_quiet(nb2(x)), title, cause)
    expect_match(
      msg,
      "Fit the model with `glmmTMB()` (`family = nbinom2`), which weights its likelihood.",
      fixed = TRUE
    )
  }
  # Theta estimated.
  .zwe_expect_refused(
    .zwe_quiet(lme4::glmer.nb(
      ftv ~ age + lwt10 + (1 | id),
      data = .zwe_drop(d),
      weights = w
    )),
    title,
    cause
  )
  # Without weights the fit is tabulated.
  expect_s3_class(
    .zwe_quiet(as_regression_frame(.zwe_quiet(lme4::glmer(
      ftv ~ age + lwt10 + (1 | id),
      family = MASS::negative.binomial(2),
      data = d
    )))),
    "spicy_regression_frame"
  )
  # The remedy: the same model, its likelihood weighted.
  skip_if_not_installed("glmmTMB")
  g <- glmmTMB::glmmTMB(
    ftv ~ age + lwt10 + (1 | id),
    family = glmmTMB::nbinom2,
    data = .zwe_drop(d),
    weights = w
  )
  expect_s3_class(.zwe_quiet(as_regression_frame(g)), "spicy_regression_frame")
})

test_that("glmer sentinel: the weighted negative binomial is not the weighted model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_drop(.zwe_data())
  # Integer weights against the same rows repeated, which is the weighted
  # maximum likelihood. lme4 2.1.0, 2026-12-18: fixed effects 0.307 apart
  # (largest relative difference), logLik -657.93 against -409.87.
  weighted <- .zwe_quiet(lme4::glmer(
    ftv ~ age + lwt10 + (1 | id),
    family = MASS::negative.binomial(2),
    data = d,
    weights = w
  ))
  repeated <- .zwe_quiet(lme4::glmer(
    ftv ~ age + lwt10 + (1 | id),
    family = MASS::negative.binomial(2),
    data = d[rep(seq_len(nrow(d)), d$w), ]
  ))
  gap <- .zwe_gap(weighted, repeated)
  if (!isTRUE(gap > 0.01)) {
    skip(
      "lme4 now weights its negative binomial log-likelihood: lift the refusal of a weighted negative binomial fit in .refuse_glmer_zero_weights()."
    )
  }
  expect_gt(gap, 0.01)
})

test_that("glmer: a family that was not measured is refused", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_data()
  # lme4 fits a family it does not know by its R functions: a Poisson
  # family under another name stands for one.
  fam <- stats::poisson()
  fam$family <- "mypoisson"
  m <- .zwe_quiet(lme4::glmer(
    ftv ~ age + lwt10 + (1 | id),
    family = fam,
    data = d,
    weights = w
  ))
  expect_identical(stats::family(m)$family, "mypoisson")
  expect_error(
    as_regression_frame(m),
    "12 row(s) have a prior weight of 0, and a `mypoisson` family has not been checked to leave them out.",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("glmer Gamma and inverse Gaussian: tabulated while every level keeps an observation", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_scattered()
  dD <- .zwe_drop(d)
  for (fam in list(Gamma("log"), inverse.gaussian("log"))) {
    f <- function(x) {
      lme4::glmer(
        bwk ~ age + smoke + lwt10 + (1 | id),
        family = fam,
        data = x,
        weights = w
      )
    }
    fZ <- .zwe_quiet(f(d))
    fD <- .zwe_quiet(f(dD))
    # lme4's own estimates are the same fit (1e-8 apart on Windows,
    # 2026-12-18): the comparison below holds them to 1e-6.
    out <- .zwe_expect_same(fZ, fD)
    expect_identical(out$a$info$n_obs, 181L)
    # By hand: BIC = -2 logLik + df log(181), from lme4's logLik (the
    # same for the fit without the 8 rows of weight 0, checked above);
    # lme4's own BIC takes log(189).
    ll <- stats::logLik(fZ)
    expect_equal(
      out$a$info$fit_stats$bic,
      -2 * as.numeric(ll) + attr(ll, "df") * log(181),
      tolerance = 1e-10
    )
  }
})

test_that("glmer binomial and Poisson: tabulated with a level of weight 0, any link", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .zwe_data()
  dD <- .zwe_drop(d)
  fits <- list(
    function(x) {
      lme4::glmer(
        low ~ age + smoke + lwt10 + (1 | id),
        family = binomial("probit"),
        data = x,
        weights = w
      )
    },
    function(x) {
      lme4::glmer(
        ftv ~ age + lwt10 + (1 | id),
        family = poisson("sqrt"),
        data = x,
        weights = w
      )
    }
  )
  for (f in fits) {
    fZ <- .zwe_quiet(f(d))
    fD <- .zwe_quiet(f(dD))
    out <- .zwe_expect_same(fZ, fD)
    expect_identical(out$a$info$n_obs, 177L)
    expect_identical(out$a$info$n_groups, c(id = 39L))
  }
  # lme4 (2.1.0) stops on the last fit where the coefficients are 0.
  expect_type(.glmer_deviance(fZ), "closure")
})

# ---- gam and bam -------------------------------------------------------------

test_that("gam and bam with zero weights are refused", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  d <- .zwe_data()
  dD <- .zwe_drop(d)
  cause <- paste0(
    "12 row(s) have a prior weight of 0, and the fit counts them: its ",
    "residual df, its fit statistics and the basis of its smooth terms ",
    "take every row."
  )
  fits <- list(
    function(x) mgcv::gam(bwt ~ s(age) + lwt, data = x, weights = w),
    function(x) mgcv::bam(bwt ~ s(age) + lwt, data = x, weights = w),
    # Without a smooth term: the closest a gam comes to the fit without
    # these rows, and its adjusted R2 still differs (0.0515 against
    # 0.0505, mgcv 1.9.5).
    function(x) {
      mgcv::gam(
        low ~ age + smoke + lwt,
        family = binomial,
        data = x,
        weights = w
      )
    }
  )
  for (f in fits) {
    fZ <- f(d)
    .zwe_expect_refused(
      fZ,
      sprintf("A `%s` fit with zero weights is not supported.", class(fZ)[1L]),
      cause
    )
    expect_s3_class(
      .zwe_quiet(as_regression_frame(f(dD))),
      "spicy_regression_frame"
    )
  }
})

test_that("gam sentinel: mgcv counts the rows of weight 0", {
  skip_on_cran()
  skip_if_not_installed("mgcv")
  d <- .zwe_data()
  dD <- .zwe_drop(d)
  # mgcv 1.9.5, 2026-12-18: s(age) coefficients 0.087 apart, residual df
  # 185.2 against 173.2, AIC Inf (gaussian log-likelihood with log(0));
  # bam 0.388 apart; without a smooth term the coefficients are equal and
  # the adjusted R2 is not (0.0515 against 0.0505).
  g <- function(x) mgcv::gam(bwt ~ s(age) + lwt, data = x, weights = w)
  gZ <- g(d)
  gD <- g(dD)
  b <- function(x) mgcv::bam(bwt ~ s(age) + lwt, data = x, weights = w)
  bZ <- b(d)
  bD <- b(dD)
  p <- function(x) {
    mgcv::gam(low ~ age + smoke + lwt, family = binomial, data = x, weights = w)
  }
  .zwe_sentinel(
    .zwe_gap(gZ, gD) > 0.01 &&
      gZ$df.residual - gD$df.residual > 11 &&
      .zwe_gap(bZ, bD) > 0.01 &&
      abs(summary(p(d))$r.sq - summary(p(dD))$r.sq) > 1e-4,
    "mgcv",
    ".gam_refuse_zero_weights()"
  )
})

# ---- rlm ---------------------------------------------------------------------

test_that("rlm with zero weights: refused under inv.var, tabulated under case", {
  skip_on_cran()
  d <- .zwe_data()
  dD <- .zwe_drop(d)
  title <- "An `rlm` fit with zero weights is not supported."
  cause <- paste0(
    "12 row(s) have a prior weight of 0, and the fit counts them: under ",
    "`wt.method = \"inv.var\"` its scale is taken over every row, and its ",
    "estimates are not those of the model without these rows."
  )
  .zwe_expect_refused(
    MASS::rlm(bwt ~ age + smoke + lwt, data = d, weights = w),
    title,
    cause
  )
  .zwe_expect_refused(
    MASS::rlm(
      bwt ~ age + smoke + lwt,
      data = d,
      weights = w,
      wt.method = "inv.var"
    ),
    title,
    cause
  )
  # `wt.method = "case"` written in the call: the table of the fit without
  # these rows.
  f <- function(x) {
    MASS::rlm(
      bwt ~ age + smoke + lwt,
      data = x,
      weights = w,
      wt.method = "case"
    )
  }
  .zwe_expect_same(f(d), f(dD))
  # The remedy of "inv.var".
  expect_s3_class(
    as_regression_frame(MASS::rlm(
      bwt ~ age + smoke + lwt,
      data = dD,
      weights = w
    )),
    "spicy_regression_frame"
  )
})

test_that("a weighted rlm must write its wt.method in the call", {
  skip_on_cran()
  d <- .zwe_drop(.zwe_data())
  title <- "A weighted `rlm` fit must write its `wt.method` in the call, in full."
  cause <- paste0(
    "`summary.rlm()` reads the method in the call: passed by a variable or ",
    "abbreviated, it is taken for `\"inv.var\"`, and a fit by case weights ",
    "gets the standard errors of the other method."
  )
  wm <- "case"
  wi <- "inv.var"
  # By a variable, whatever it holds, and abbreviated: weights all
  # positive, then with rows of weight 0.
  for (x in list(d, .zwe_data())) {
    for (fit in list(
      MASS::rlm(bwt ~ age + smoke + lwt, data = x, weights = w, wt.method = wm),
      MASS::rlm(bwt ~ age + smoke + lwt, data = x, weights = w, wt.method = wi),
      MASS::rlm(bwt ~ age + smoke + lwt, data = x, weights = w, wt.method = "c")
    )) {
      msg <- .zwe_expect_refused(fit, title, cause)
      expect_match(
        msg,
        "Write `wt.method = \"case\"` or `wt.method = \"inv.var\"` in the call.",
        fixed = TRUE
      )
    }
  }
  # Written in full, or left to its default, the fit is tabulated, and
  # the case weights give the table of the same rows repeated.
  for (fit in list(
    MASS::rlm(bwt ~ age + smoke + lwt, data = d, weights = w),
    MASS::rlm(
      bwt ~ age + smoke + lwt,
      data = d,
      weights = w,
      wt.method = "inv.var"
    )
  )) {
    expect_s3_class(as_regression_frame(fit), "spicy_regression_frame")
  }
  fc <- MASS::rlm(
    bwt ~ age + smoke + lwt,
    data = d,
    weights = w,
    wt.method = "case"
  )
  fe <- MASS::rlm(
    bwt ~ age + smoke + lwt,
    data = d[rep(seq_len(nrow(d)), d$w), ]
  )
  b <- function(fit) {
    x <- as_regression_frame(fit)$coefs
    x[x$estimate_type == "B", c("estimate", "std_error")]
  }
  expect_equal(b(fc)$estimate, b(fe)$estimate, tolerance = 1e-8)
  expect_equal(b(fc)$std_error, b(fe)$std_error, tolerance = 1e-8)
  # Without weights, or with weights of 1, the method plays no part:
  # the formula interface stores weights of 1 and both methods are the
  # same fit.
  f0 <- MASS::rlm(bwt ~ age + smoke + lwt, data = d)
  d$u <- 1
  for (fit in list(
    MASS::rlm(bwt ~ age + smoke + lwt, data = d, wt.method = wm),
    MASS::rlm(bwt ~ age + smoke + lwt, data = d, weights = u, wt.method = wm),
    MASS::rlm(bwt ~ age + smoke + lwt, data = d, weights = u, wt.method = "c")
  )) {
    expect_equal(b(fit)$estimate, b(f0)$estimate, tolerance = 1e-10)
    expect_equal(b(fit)$std_error, b(f0)$std_error, tolerance = 1e-10)
  }
})

test_that("rlm sentinel: inv.var counts the rows of weight 0", {
  skip_on_cran()
  d <- .zwe_data()
  f <- function(x) MASS::rlm(bwt ~ age + smoke + lwt, data = x, weights = w)
  fZ <- f(d)
  fD <- f(.zwe_drop(d))
  # MASS 7.3-66, 2026-12-18: coefficients 0.146 apart, scale 918.1 against
  # 991.3; these rows keep the IWLS weight psi(0) = 1.
  .zwe_sentinel(
    .zwe_gap(fZ, fD) > 0.01 && all(fZ$w[d$w == 0] == 1),
    "MASS",
    ".rlm_refuse_weights()"
  )
})

test_that("rlm sentinel: summary.rlm() reads the method in the call", {
  skip_on_cran()
  d <- .zwe_drop(.zwe_data())
  wm <- "case"
  se <- function(fit) summary(fit)$coefficients[, "Std. Error"]
  written <- se(MASS::rlm(
    bwt ~ age + smoke + lwt,
    data = d,
    weights = w,
    wt.method = "case"
  ))
  by_variable <- se(MASS::rlm(
    bwt ~ age + smoke + lwt,
    data = d,
    weights = w,
    wt.method = wm
  ))
  # MASS 7.3-66, 2026-12-18: standard errors 0.75 % apart (233.03 against
  # 234.78 on the intercept).
  gap <- max(abs(by_variable - written) / written)
  if (!isTRUE(gap > 1e-4)) {
    skip(
      "summary.rlm() now reads `wt.method` by its value: lift the refusal of a method not written in the call in .rlm_refuse_weights()."
    )
  }
  expect_gt(gap, 1e-4)
})

# ---- geeglm ------------------------------------------------------------------

test_that("geeglm with zero weights: refused unless the working correlation is independence", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zwe_data()
  title <- "A `geeglm` fit with zero weights is not supported."
  for (cs in c("exchangeable", "ar1")) {
    fZ <- .zwe_quiet(geepack::geeglm(
      low ~ age + smoke + lwt,
      id = id,
      family = binomial,
      corstr = cs,
      data = d,
      weights = w
    ))
    .zwe_expect_refused(
      fZ,
      title,
      sprintf(
        "12 row(s) have a prior weight of 0, and the fit counts them: the `%s` working correlation of a cluster is inverted over all its rows, and its estimates are not those of the model without these rows.",
        cs
      )
    )
  }
  # geepack::ohio, 6 rows of weight 0: an unstructured working
  # correlation inverts the same matrix (its fit without these rows
  # crashes geepack 1.3.13 and is not compared).
  oh <- geepack::ohio
  oh$w <- rep(c(1, 2, 1.5), length.out = nrow(oh))
  oh$w[c(6, 31, 102, 223, 401, 777)] <- 0
  oh$wave <- oh$age + 3L
  fu <- .zwe_quiet(geepack::geeglm(
    resp ~ age + smoke,
    id = id,
    family = binomial,
    data = oh,
    weights = w,
    waves = wave,
    corstr = "unstructured"
  ))
  .zwe_expect_refused(fu, title, "the `unstructured` working correlation")
})

test_that("geeglm sentinel: a working correlation other than independence counts the rows of weight 0", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .zwe_data()
  f <- function(x, cs) {
    .zwe_quiet(geepack::geeglm(
      low ~ age + smoke + lwt,
      id = id,
      family = binomial,
      corstr = cs,
      data = x,
      weights = w
    ))
  }
  # geepack 1.3.13, 2026-12-18: exchangeable 4.41 apart, ar1 0.0155
  # (independence 5e-15, the "equal" case of the sweep).
  .zwe_sentinel(
    .zwe_gap(f(d, "exchangeable"), f(.zwe_drop(d), "exchangeable")) > 0.1 &&
      .zwe_gap(f(d, "ar1"), f(.zwe_drop(d), "ar1")) > 1e-3,
    "geepack",
    ".gee_refuse_zero_weights()"
  )
})

# ---- zeroinfl ----------------------------------------------------------------

test_that("a weighted negative binomial zeroinfl is refused, with or without a weight of 0", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- .zwe_data()
  f <- function(x, dist = "negbin") {
    pscl::zeroinfl(ftv ~ age + lwt10 | age, dist = dist, data = x, weights = w)
  }
  title <- "A weighted negative binomial `zeroinfl` fit is not supported."
  cause <- paste0(
    "The gradient of its theta sums every row without the weights: the ",
    "fit does not stop at the maximum of its weighted likelihood."
  )
  # Rows of weight 0, weights all positive, and a single weight that is
  # not 1.
  d1 <- d
  d1$w <- 1
  d1$w[5] <- 2
  for (x in list(d, .zwe_drop(d), d1)) {
    msg <- .zwe_expect_refused(f(x), title, cause)
    expect_match(
      msg,
      "Fit the model with `glmmTMB()` (`ziformula`, `family = nbinom2`), which weights its likelihood.",
      fixed = TRUE
    )
  }
  # Tabulated: the fit without weights, the fit whose weights are all 1,
  # and the Poisson and geometric parts under any weights.
  d1$w <- 1
  expect_s3_class(
    as_regression_frame(pscl::zeroinfl(
      ftv ~ age + lwt10 | age,
      dist = "negbin",
      data = d
    )),
    "spicy_regression_frame"
  )
  expect_s3_class(as_regression_frame(f(d1)), "spicy_regression_frame")
  for (dist in c("poisson", "geometric")) {
    expect_s3_class(as_regression_frame(f(d, dist)), "spicy_regression_frame")
  }
  # The remedy: a zero-inflated negative binomial, its likelihood
  # weighted, on the data of the sentinel below. On `ftv` of birthwt theta
  # runs to the boundary (7.7e6 on Windows, 1.4e7 on Ubuntu) and the fit
  # stopped at "false convergence (8)" on the Linux jobs of the CI. On
  # bioChemists, glmmTMB 1.1.15.2 and TMB 1.9.27, 2026-12-19: convergence
  # 0 and a positive definite Hessian on Windows and on Ubuntu
  # (rocker/r2u), theta 2.7153, logLik -3107.419654, that of the rows
  # repeated.
  skip_if_not_installed("glmmTMB")
  data("bioChemists", package = "pscl", envir = environment())
  bc <- bioChemists
  bc$w <- rep(c(1L, 3L, 2L), length.out = nrow(bc))
  g <- glmmTMB::glmmTMB(
    art ~ fem + mar + kid5 + phd + ment,
    ziformula = ~ment,
    family = glmmTMB::nbinom2,
    data = bc,
    weights = w
  )
  expect_no_warning_except_deprecated(fr <- as_regression_frame(g))
  expect_s3_class(fr, "spicy_regression_frame")
})

test_that("zeroinfl sentinel: the weighted negative binomial stops off its weighted maximum", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  data("bioChemists", package = "pscl", envir = environment())
  bc <- bioChemists
  bc$w <- rep(c(1L, 3L, 2L), length.out = nrow(bc))
  # Integer weights against the same rows repeated, which is the weighted
  # maximum likelihood.
  fw <- pscl::zeroinfl(
    art ~ fem + mar + kid5 + phd + ment | ment,
    dist = "negbin",
    data = bc,
    weights = w
  )
  fe <- pscl::zeroinfl(
    art ~ fem + mar + kid5 + phd + ment | ment,
    dist = "negbin",
    data = bc[rep(seq_len(nrow(bc)), bc$w), ]
  )
  # pscl 1.5.9, 2026-12-18: estimates 8.3e-3 apart (largest relative
  # difference), theta 2.7085 against 2.7153, logLik -3107.419983 against
  # -3107.419654.
  gap <- .zwe_gap(fw, fe)
  if (!isTRUE(gap > 1e-3)) {
    skip(
      "pscl now weights the gradient of theta: lift .zeroinfl_refuse_weighted_negbin()."
    )
  }
  expect_gt(gap, 1e-3)
})

# ---- selection ---------------------------------------------------------------
#
# By maximum likelihood the estimates are those of the fit without the
# rows of weight 0, and only the counts take these rows (nObs, N1, the df
# of the t-tests, the BIC): the frame takes them on the rows of positive
# weight, and the table is that of the fit without these rows
# (dev/decisions/2026-12-18-selection-logistf-subset.md). In two steps
# the estimates count them: refused.

# The selection model of these tests, by maximum likelihood with a tight
# tolerance, so that two fits agree to 1e-11 (measured on Windows,
# sampleSelection 1.2.16) and the comparison holds on any system. A
# two-step fit has no optimizer and takes no `reltol`.
.zwe_sel <- function(x, method = "ml", ...) {
  fs <- I(smoke == "yes") ~ age + lwt + race
  fo <- bwt ~ age + lwt + ht
  .zwe_quiet(
    if (identical(method, "ml")) {
      sampleSelection::selection(
        fs,
        fo,
        data = x,
        weights = x$w,
        reltol = 1e-14,
        ...
      )
    } else {
      sampleSelection::selection(
        fs,
        fo,
        data = x,
        weights = x$w,
        method = method,
        ...
      )
    }
  )
}

test_that("selection by maximum likelihood with zero weights: the table of the fit without these rows", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  fZ <- .zwe_sel(d)
  fD <- .zwe_sel(.zwe_drop(d))
  # Two fits of the optimizer: 3e-12 apart on the estimates, 2e-11 on p
  # (measured, Windows), held to 1e-6 and 1e-3.
  res <- .zwe_expect_same(fZ, fD, tol = 1e-6)
  # Values computed apart, on the fit without these rows: n 177, the df
  # of the t-tests nObs - k = 166 (summary()), the outcome observed for
  # 70, the BIC -2 logLik + 11 log(177) (2659.618, stats::BIC() of that
  # fit), the log-likelihood of the fit with these rows.
  a <- res$a
  expect_identical(as.integer(a$info$n_obs), sum(d$w > 0))
  expect_identical(as.integer(a$info$n_obs), 177L)
  expect_equal(unique(a$coefs$df[!is.na(a$coefs$df)]), fD$param$df)
  expect_equal(fD$param$df, 166)
  expect_equal(a$info$extras$n_outcome_observed, fD$param$N1)
  expect_equal(a$info$extras$n_outcome_observed, 70)
  # Of the 12 rows of weight 0, 4 are selected (their outcome observed)
  # and 8 are not: N1 74 - 4 = 70, read in the data.
  expect_identical(sum(d$w == 0 & d$smoke == "yes"), 4L)
  expect_identical(sum(d$w == 0 & d$smoke == "no"), 8L)
  expect_identical(fZ$param$N1 - 4L, 70L)
  expect_false(is.null(.selection_fit_rows(fZ)))
  ll <- stats::logLik(fZ)
  expect_equal(
    a$info$fit_stats$bic,
    -2 * as.numeric(ll) + attr(ll, "df") * log(177),
    tolerance = 1e-10
  )
  # Two fits: their logLik agree to 1e-12 (measured), held to 1e-6.
  expect_equal(a$info$fit_stats$bic, stats::BIC(fD), tolerance = 1e-6)
  # The p of a row: summary()'s t on 166 df.
  sm <- summary(fZ)$estimate
  row <- a$coefs[a$coefs$term == "outcome: age", ]
  t_age <- sm[fZ$param$index$betaO[2L], "t value"][[1L]]
  expect_identical(rownames(sm)[fZ$param$index$betaO[2L]], "age")
  expect_equal(
    row$p_value,
    2 * stats::pt(abs(t_age), 166, lower.tail = FALSE),
    tolerance = 1e-10
  )
  # The note says it.
  txt <- paste(
    capture.output(print(.zwe_quiet(table_regression(fZ)))),
    collapse = " "
  )
  expect_match(txt, "Outcome observed for 70 of 177.", fixed = TRUE)
  expect_match(txt, "t distribution with 166 df", fixed = TRUE)
})

test_that("selection with zero weights: data sorted after the fit are not paired with its weights", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  fZ <- .zwe_sel(d)
  aligned <- function(f) {
    g <- f$gradientObs
    .selection_rows_aligned(
      .selection_fit_rows(f),
      g,
      rowSums(abs(g)),
      f$param$index$betaO
    )
  }
  # Intact data: the counts are read in the data (4 rows of weight 0
  # selected, 8 not; n0 12, n1 74 - 4 = 70).
  expect_true(aligned(fZ))
  intact <- .selection_zero_weights(fZ)
  expect_identical(intact, list(n0 = 12L, n1 = 70L))
  a0 <- as_regression_frame(fZ)
  # The data of the call (`x`, where the formula was made) sorted at
  # random after the fit: nObs and N1 are the same, the rows are not.
  # Paired with the weights of the fit, the selection indicator of today
  # would give n1 67 (measured on the code without the check).
  env <- environment(fZ$termsS)
  set.seed(1)
  assign("x", d[sample(nrow(d)), ], envir = env)
  rows <- .selection_fit_rows(fZ)
  expect_false(is.null(rows))
  expect_false(sum(rows$ys == 1L & rows$w != 0) == 70L)
  # The check sets them aside, and the gradient gives the counts of the
  # fit: the same table.
  expect_false(aligned(fZ))
  expect_identical(.selection_zero_weights(fZ), intact)
  a1 <- as_regression_frame(fZ)
  expect_identical(a1$info$n_obs, a0$info$n_obs)
  expect_identical(
    a1$info$extras$n_outcome_observed,
    a0$info$extras$n_outcome_observed
  )
  expect_identical(a1$coefs, a0$coefs)
})

test_that("selection with zero weights started elsewhere, and a row of weight 0 with a missing value", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  fZ <- .zwe_sel(d)
  fD <- .zwe_sel(.zwe_drop(d))
  # A fit started elsewhere keeps no weights (no two-step start): its
  # gradient by observation, 0 on the rows of weight 0, says which.
  fS <- .zwe_sel(d, start = stats::coef(fZ))
  expect_null(fS$twoStep)
  expect_null(fS$weights)
  .zwe_expect_same(fS, fD, tol = 1e-6)
  # The gradient route, the data being out of reach (no terms of the
  # selection equation to read them with): the same counts.
  fG <- fZ
  fG$termsS <- NULL
  expect_null(.selection_fit_rows(fG))
  expect_identical(
    .selection_zero_weights(fG),
    .selection_zero_weights(fZ)
  )
  # The two invariants of the gradient route, forced on a modified object.
  # More rows with a gradient of 0 than the weights hold zeros (a density
  # that underflowed, forged on a row of weight 1):
  forged <- fG
  forged$gradientObs[which(d$w > 0)[1L], ] <- 0
  .zwe_expect_refused(
    forged,
    "A `selection` fit with zero weights is not supported.",
    "13 row(s) have a gradient of 0 where the weights hold 12 zero(s)"
  )
  # More outcomes taken off than rows of weight 0 (selected rows read as
  # unselected, forged on the outcome columns of every selected row):
  forged <- fG
  forged$gradientObs[, forged$param$index$betaO] <- 0
  .zwe_expect_refused(
    forged,
    "A `selection` fit with zero weights is not supported.",
    "74 outcome(s) observed would be taken off for 12 row(s) of weight 0"
  )
  # A row of weight 0 that a missing value drops anyway (row 4): the
  # weights count it among their 12 zeros, the fit has 11 rows of weight
  # 0, and n is 176 as without these rows (row 60 dropped on both sides).
  dm <- d
  dm$lwt[c(4, 60)] <- NA
  expect_identical(sum(dm$w == 0), 12L)
  fZm <- .zwe_sel(dm)
  fDm <- .zwe_sel(.zwe_drop(dm))
  a <- .zwe_expect_same(fZm, fDm, tol = 1e-6)$a
  expect_identical(as.integer(a$info$n_obs), fDm$param$nObs)
  expect_identical(as.integer(a$info$n_obs), 176L)
})

test_that("selection with a binary outcome: weighted, tabulated; zero weights stop the fit", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  fb <- function(x) {
    .zwe_quiet(sampleSelection::selection(
      I(smoke == "yes") ~ age + lwt + race,
      I(bwt < 2500) ~ age + lwt,
      data = x,
      weights = x$w
    ))
  }
  # Positive weights: n and N1 those of the fit (no row of weight 0).
  d1 <- d
  d1$w[d1$w == 0] <- 1
  f1 <- fb(d1)
  a <- as_regression_frame(f1)
  expect_identical(as.integer(a$info$n_obs), 189L)
  expect_equal(a$info$extras$n_outcome_observed, f1$param$N1)
  expect_null(.selection_zero_weights(f1))
  # Sentinel, sampleSelection 1.2.16: with a row of weight 0 the fit stops
  # ("NA in the initial gradient"). The day it runs, check its counts
  # against the fit without these rows, as for a continuous outcome.
  zw <- tryCatch(fb(d), error = function(e) e)
  if (!inherits(zw, "error")) {
    skip(paste0(
      "sampleSelection now fits a binary outcome with zero weights: test ",
      "its n and N1 against the fit without these rows."
    ))
  }
  expect_s3_class(zw, "error")
})

test_that("selection with zero weights in two steps is refused", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  msg <- .zwe_expect_refused(
    .zwe_sel(d, method = "2step"),
    "A two-step `selection` fit with zero weights is not supported.",
    "12 row(s) have a prior weight of 0, and the fit counts them: its n takes every row, and its estimates are not those of the model without these rows."
  )
  expect_match(msg, .zwe_engine_remedy, fixed = TRUE)
  # The remedy, and a weighted fit without a weight of 0.
  dD <- .zwe_drop(d)
  expect_s3_class(
    as_regression_frame(.zwe_sel(dD, method = "2step")),
    "spicy_regression_frame"
  )
  d1 <- d
  d1$w[d1$w == 0] <- 1
  expect_s3_class(
    as_regression_frame(.zwe_sel(d1, method = "2step")),
    "spicy_regression_frame"
  )
})

test_that("selection sentinels: the counts take the rows of weight 0; in two steps the estimates too", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  dD <- .zwe_drop(d)
  fZ <- .zwe_sel(d)
  fD <- .zwe_sel(dD)
  # sampleSelection 1.2.16, 2026-12-18: nObs 189 against 177, df 178
  # against 166; estimates 3e-13 apart with tight tolerances, logLik
  # equal. The day nObs leaves these rows out, check that the gradient by
  # observation does too, else .selection_zero_weights() counts them twice.
  if (fZ$param$nObs == fD$param$nObs) {
    skip(paste0(
      "sampleSelection now leaves the rows of weight 0 out of nObs: ",
      "check .selection_zero_weights() against its gradient by observation."
    ))
  }
  expect_identical(fZ$param$nObs - fD$param$nObs, 12L)
  # Zeros of construction (weight 0 times the score), not a comparison
  # of two computed numbers.
  expect_identical(sum(rowSums(abs(fZ$gradientObs)) == 0), 12L)
  expect_equal(
    unlist(stats::coef(fZ)),
    unlist(stats::coef(fD)),
    tolerance = 1e-6
  )
  # Two steps: 0.6 % apart (2026-12-18).
  gap <- .zwe_gap(
    .zwe_sel(d, method = "2step"),
    .zwe_sel(dD, method = "2step")
  )
  if (!isTRUE(gap > 1e-3)) {
    skip(
      "sampleSelection now leaves the rows of weight 0 out of a two-step fit: lift .selection_refuse_zero_weights()."
    )
  }
  expect_gt(gap, 1e-3)
})

test_that("selection: the kind of the weights follows the rule of an lm", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  d$w[d$w == 0] <- 1
  wk <- function(fit) as_regression_frame(fit)$info$weights_kind
  fP <- .zwe_sel(d)
  expect_identical(wk(fP), "case")
  expect_identical(wk(.zwe_sel(d, method = "2step")), "case")
  # Started elsewhere: no weights kept, the call says weighted.
  expect_identical(wk(.zwe_sel(d, start = stats::coef(fP))), "case")
  d$w <- 2
  expect_identical(wk(.zwe_sel(d)), "none")
  expect_identical(
    wk(.zwe_quiet(sampleSelection::selection(
      I(smoke == "yes") ~ age + lwt + race,
      bwt ~ age + lwt + ht,
      data = d
    ))),
    "none"
  )
})

test_that("a weighted treatReg fit is refused: its weights are ignored", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  d$w[d$w == 0] <- 1
  tr <- function(...) {
    .zwe_quiet(sampleSelection::treatReg(
      smoke == "yes" ~ age + lwt + race,
      bwt ~ age + I(smoke == "yes") + ht,
      data = d,
      ...
    ))
  }
  fW <- tr(weights = d$w)
  fU <- tr()
  msg <- .zwe_expect_refused(
    fW,
    "A weighted treatment-effects `selection` fit is not supported.",
    "Its fitting function ignores `weights`: the fit is that of the model without weights."
  )
  expect_match(msg, "Refit the model without `weights`.", fixed = TRUE)
  # The remedy.
  expect_s3_class(as_regression_frame(fU), "spicy_regression_frame")
  # Sentinel, sampleSelection 1.2.16: the weighted fit is the fit without
  # weights, to the bit (gap 0 measured: the weights never reach the
  # fit), held to the default tolerance of all.equal().
  if (!isTRUE(all.equal(stats::coef(fW), stats::coef(fU)))) {
    skip(
      "sampleSelection now weights a treatReg fit: lift .selection_refuse_ignored_weights()."
    )
  }
  expect_equal(stats::coef(fW), stats::coef(fU))
})

test_that("a two-step selection fit without its lm component is refused with the cause", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  d <- .zwe_data()
  h <- sampleSelection::heckit(
    I(smoke == "yes") ~ age + lwt + race,
    bwt ~ age + lwt + ht,
    data = d
  )
  h0 <- h
  h0$lm <- NULL
  # sampleSelection's summary() stops on an error of its own.
  expect_error(summary(h0))
  .zwe_expect_refused(
    h0,
    "This two-step `selection` fit has no `lm` component.",
    "Its summary reads the second-step regression kept in `lm`"
  )
  # The remedy: the object as heckit() returns it.
  expect_s3_class(as_regression_frame(h), "spicy_regression_frame")
})
