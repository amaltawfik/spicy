# ---------------------------------------------------------------------------
# Rows of prior weight 0: the Nakagawa R2 of glmer and glmmTMB fits, and
# mlogit fits refused.
#
# The R2 of a fit with rows of weight 0 is that of the same model refitted
# without them. The variances run over the rows of positive weight. A Gamma
# glmer is refitted on those rows, when its estimates are those of the fit;
# where they are not, the R2 is left out with the cause. The lme4 fits whose estimates count these rows (a gaussian family
# with a link, a negative binomial one, a group left without an
# observation) are refused before (test-rows_zero_weights_engine.R).
# Decision records: dev/decisions/2026-12-17-lignes-poids-nuls-r2-mlogit.md,
# dev/decisions/2026-12-18-lignes-poids-nuls-moteur.md.
# ---------------------------------------------------------------------------

# MASS::birthwt, weights 1 to 3, 8 rows of weight 0 and every row of
# cluster 40 at weight 0: 12 rows of weight 0, 177 observations.
.nz_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$id <- rep(1:40, length.out = nrow(d))
  d <- d[order(d$id), ]
  rownames(d) <- NULL
  d$w <- rep(c(1, 2, 3), length.out = nrow(d))
  d$w[c(4, 17, 50, 51, 120, 130, 150, 170)] <- 0
  d$w[d$id == 40] <- 0
  d$lwt10 <- d$lwt / 10
  d$bwk <- d$bwt / 1000
  d$expo <- d$age / 10
  d
}

# A Gamma glmer whose rows weigh 0 or 1, 8 of them 0, each level of `id`
# keeping an observation.
.nz_gamma_glmer <- function() {
  d <- .nz_data()
  d <- d[d$id != 40, ]
  d$w <- as.numeric(d$w > 0)
  suppressMessages(lme4::glmer(
    bwk ~ age + lwt10 + (1 | id),
    family = Gamma("log"),
    data = d,
    weights = w
  ))
}

.nz_drop <- function(d) {
  out <- d[d$w > 0, ]
  rownames(out) <- NULL
  out
}

# The frame of a fit, the warnings of spicy recorded, those of the engine
# muffled.
.nz_frame <- function(fit) {
  msg <- character(0)
  fr <- withCallingHandlers(
    as_regression_frame(fit),
    warning = function(w) {
      if (inherits(w, "spicy_warning")) {
        msg <<- c(msg, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  list(frame = fr, warn = msg)
}

# Every fit statistic and every number of the coefficient rows of the two
# frames, the two R2 included; no warning of spicy on either. `coefs =
# FALSE` for a basis computed on the rows (`poly()`), which differs
# between the two fits while the model is the same.
.nz_expect_same <- function(fZ, fD, tol, coefs = TRUE) {
  a <- .nz_frame(fZ)
  b <- .nz_frame(fD)
  expect_identical(a$warn, character(0))
  expect_identical(b$warn, character(0))
  fa <- unlist(a$frame$info$fit_stats)
  fb <- unlist(b$frame$info$fit_stats)
  keep <- intersect(names(fa), names(fb))
  keep <- keep[vapply(fb[keep], is.numeric, logical(1))]
  expect_true(all(c("r2_marginal", "r2_conditional") %in% keep))
  expect_true(is.finite(fa[["r2_marginal"]]))
  expect_equal(fa[keep], fb[keep], tolerance = tol)
  num <- names(a$frame$coefs)[vapply(a$frame$coefs, is.numeric, logical(1))]
  for (col in if (coefs) num) {
    expect_equal(
      a$frame$coefs[[col]],
      b$frame$coefs[[col]],
      tolerance = tol,
      info = col
    )
  }
  invisible(list(a = a$frame, b = b$frame))
}

test_that("zero weights: the Nakagawa R2 of the native families is that of the fit without these rows", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  d <- .nz_data()
  dD <- .nz_drop(d)
  g <- function(x) {
    lme4::glmer(
      ftv ~ age + lwt10 + (1 | id),
      family = poisson,
      data = x,
      weights = w
    )
  }
  out <- .nz_expect_same(g(d), g(dD), tol = 1e-5)
  # By hand on the rows counted by their weight, a row of weight 0 left out
  # (Nakagawa et al. 2017, eq. 5.8): sigma2_f the variance of X b, sigma2_u
  # that of the intercepts, the distribution variance log(1 + 1 / lambda),
  # lambda = exp(b0 + s2 / 2) of the null model on the same rows. Until
  # 2026-12-23 each row counted once, as performance does: 0.0957.
  fZ <- g(d)
  X <- stats::model.matrix(fZ)[rep(seq_len(nrow(d)), d$w), , drop = FALSE]
  s2_f <- stats::var(as.vector(X %*% lme4::fixef(fZ)))
  s2_u <- as.numeric(lme4::VarCorr(fZ)$id)
  f0 <- lme4::glmer(
    ftv ~ 1 + (1 | id),
    family = poisson,
    data = dD,
    weights = w
  )
  lambda <- exp(lme4::fixef(f0)[[1L]] + 0.5 * as.numeric(lme4::VarCorr(f0)$id))
  total <- s2_f + s2_u + log1p(1 / lambda)
  expect_equal(out$a$info$fit_stats$r2_marginal, s2_f / total, tolerance = 1e-8)
  expect_equal(
    out$a$info$fit_stats$r2_conditional,
    (s2_f + s2_u) / total,
    tolerance = 1e-8
  )
  expect_equal(out$a$info$fit_stats$r2_marginal, 0.0910, tolerance = 1e-3)

  # A random slope: the mean of z W z' runs over the same rows.
  t <- function(x) {
    glmmTMB::glmmTMB(
      bwk ~ age + smoke + lwt10 + (1 + age | id),
      data = x,
      weights = w
    )
  }
  .nz_expect_same(t(d), t(dD), tol = 1e-5)
  # An offset, taken out of the fixed part on the rows of positive weight.
  o <- function(x) {
    glmmTMB::glmmTMB(
      ftv ~ age + lwt10 + offset(log(expo)) + (1 | id),
      family = poisson,
      data = x,
      weights = w
    )
  }
  .nz_expect_same(o(d), o(dD), tol = 1e-5)
})

test_that("zero weights: the R2 of a family read by performance comes from the refit without these rows", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("performance")
  d <- .nz_data()
  dD <- .nz_drop(d)
  nb <- function(x) {
    glmmTMB::glmmTMB(
      ftv ~ age + lwt10 + (1 | id),
      family = glmmTMB::nbinom2,
      data = x,
      weights = w
    )
  }
  out <- .nz_expect_same(nb(d), nb(dD), tol = 1e-6)
  # performance called on the fit of the rows repeated by their weight. On
  # the weighted fit it counts each row once: 0.096878 / 0.349656 without
  # the rows of weight 0, 0.100840 / 0.352510 with them (2026-12-17).
  long <- d[rep(seq_len(nrow(d)), d$w), ]
  long$w <- 1
  r <- performance::r2_nakagawa(nb(long), verbose = FALSE)
  expect_equal(
    out$a$info$fit_stats$r2_marginal,
    as.numeric(r$R2_marginal),
    tolerance = 1e-4
  )
  expect_equal(
    out$a$info$fit_stats$r2_conditional,
    as.numeric(r$R2_conditional),
    tolerance = 1e-4
  )
  # Gamma, with terms the frame holds as columns of their own.
  ga <- function(x) {
    glmmTMB::glmmTMB(
      bwk ~ poly(age, 2) + log(lwt) + (1 | id),
      family = Gamma(link = "log"),
      data = x,
      weights = w
    )
  }
  .nz_expect_same(ga(d), ga(dD), tol = 1e-6, coefs = FALSE)
  # An offset given as an argument.
  oa <- function(x) {
    glmmTMB::glmmTMB(
      ftv ~ age + lwt10 + (1 | id),
      offset = log(expo),
      family = glmmTMB::nbinom2,
      data = x,
      weights = w
    )
  }
  .nz_expect_same(oa(d), oa(dD), tol = 1e-6)
})

test_that("zero weights: the R2 is left out where the estimates are not those of the refit", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- .nz_gamma_glmer()
  expect_identical(.nz_frame(m)$warn, character(0))
  # The lme4 fits that reached this guard (a Gamma fit with a group left
  # without an observation, a gaussian one with a link) are refused
  # before it. A refit on other rows stands for a refit whose estimates are
  # not those of the fit.
  refit <- .nakagawa_refit_on_rows
  local_mocked_bindings(.nakagawa_refit_on_rows = function(fit, rows) {
    refit(fit, rows & seq_along(rows) > 20)
  })
  out <- .nz_frame(m)
  expect_length(out$warn, 1L)
  expect_match(
    out$warn,
    "8 row(s) have a prior weight of 0, and the estimates of the model change without them",
    fixed = TRUE
  )
  expect_true(is.na(out$frame$info$fit_stats$r2_marginal))
  expect_true(is.na(out$frame$info$fit_stats$r2_conditional))
  # Not asked, not computed, no warning.
  fallback <- 0L
  withCallingHandlers(
    table_regression(m, show_fit_stats = "nobs"),
    warning = function(w) {
      if (inherits(w, "spicy_fallback")) {
        fallback <<- fallback + 1L
      }
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(fallback, 0L)
})

test_that("zero weights: the R2 is left out when the refit fails", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  m <- .nz_gamma_glmer()
  local_mocked_bindings(.nakagawa_refit_on_rows = function(fit, rows) NULL)
  expect_warning(
    fs <- as_regression_frame(m)$info$fit_stats,
    "and the model could not be refitted without them",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true(is.na(fs$r2_marginal))
})

# ---- mlogit ---------------------------------------------------------------

# mlogit::Heating, 900 choice situations, weights 1 to 3, 9 of weight 0.
.nz_heating <- function() {
  data("Heating", package = "mlogit", envir = environment())
  h <- Heating
  h$w <- rep(c(1, 2, 3), length.out = nrow(h))
  h$w[c(3, 30, 111, 222, 400, 401, 650, 777, 880)] <- 0
  h
}

.nz_mlogit <- function(h) {
  mlogit::mlogit(
    depvar ~ ic + oc | income,
    data = mlogit::mlogit.data(
      h,
      shape = "wide",
      choice = "depvar",
      varying = 3:12,
      idx = list("idcase")
    ),
    weights = w
  )
}

test_that("zero weights: an mlogit fit is refused, with the cause and the remedy", {
  skip_on_cran()
  skip_if_not_installed("mlogit")
  h <- .nz_heating()
  fZ <- .nz_mlogit(h)
  err <- expect_error(as_regression_frame(fZ), class = "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "9 choice situation(s) have a weight of 0",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err),
    "Drop the choice situations of weight 0",
    fixed = TRUE
  )
  expect_error(table_regression(fZ), class = "spicy_unsupported")
  # mlogit() itself: the estimates are those of the fit without these
  # situations, the log-likelihood is that fit's times 900 / 891 (the
  # weights divided by their mean over all 900, R/mlogit.R line 412).
  fD <- .nz_mlogit(h[h$w > 0, ])
  # Default tolerance of the optimizer.
  expect_equal(stats::coef(fZ), stats::coef(fD), tolerance = 1e-4)
  expect_equal(
    as.numeric(stats::logLik(fZ)),
    as.numeric(stats::logLik(fD)) * 900 / 891,
    tolerance = 1e-8
  )
  # Without a weight of 0, the fit is read as before.
  fr <- as_regression_frame(fD)
  expect_identical(fr$info$n_obs, 891L)
})
