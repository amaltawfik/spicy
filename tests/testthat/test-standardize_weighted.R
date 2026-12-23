# ---------------------------------------------------------------------------
# Weighted fits: the SDs of standardized coefficients, the RMSE and the
# one-SD step of the AME are weighted (decision of 2026-12-18).
#
# General rule: the weights are brought to the number n of rows of
# positive weight, denominator n - 1 (lm.beta, Stata's aweights): the
# result does not depend on the scale of the weights. Exception: integer
# prior weights of a binomial or quasi-binomial fit are numbers of trials,
# denominator sum(w) - 1, so a grouped fit equals its 0/1 rows. RMSE:
# sqrt(sum(w e^2) / sum(w)), over the trials for a binomial fit. Decision
# record: dev/decisions/2026-12-18-standardisation-ponderee.md.
# ---------------------------------------------------------------------------

.stw_data <- function() {
  d <- MASS::birthwt
  d$smoke <- factor(d$smoke, labels = c("no", "yes"))
  d$race <- factor(d$race, labels = c("white", "black", "other"))
  set.seed(1218)
  d$wi <- sample(1:3, nrow(d), replace = TRUE)
  d$wf <- round(stats::runif(nrow(d), 0.4, 2.5), 3)
  d
}

.stw_beta <- function(fit, method, ...) {
  l <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      standardized = method,
      output = "long",
      ...
    )),
    warning = function(w) {
      if (grepl("non-integer #successes", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
  b <- l[l$estimate_type == "beta", ]
  stats::setNames(b$estimate, b$term)
}

# The weighted SD of the general rule, by hand.
.stw_sd <- function(x, w) {
  w <- w * length(w) / sum(w)
  m <- sum(w * x) / sum(w)
  sqrt(sum(w * (x - m)^2) / (length(x) - 1))
}

.stw_fit_rmse <- function(fit) {
  extract_fit_stats(fit, NULL, stats::weights(fit), 1, "y")$rmse
}

test_that("lm: the betas are those of lm.beta, by hand, at any weight scale", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .stw_data()
  fit <- lm(bwt ~ age + lwt + smoke + race, data = d, weights = wf)
  # lm.beta's definition: b x SD_w(column) / SD_w(y) for every column of
  # the design. lm.beta::lm.beta() gives these values to 3e-16 (run on
  # 2026-12-18 outside the tests: lm.beta is not a declared dependency).
  mm <- model.matrix(fit)
  lb <- coef(fit) *
    apply(mm, 2, .stw_sd, w = d$wf) /
    .stw_sd(d$bwt, d$wf)
  # basic scales every column by its SD: lm.beta on every term.
  got <- .stw_beta(fit, "basic")
  expect_equal(got[names(lb)[-1]], lb[-1], tolerance = 1e-10)
  for (m in c("posthoc", "smart", "refit")) {
    expect_equal(
      .stw_beta(fit, m)[c("age", "lwt")] * if (m == "smart") 0.5 else 1,
      lb[c("age", "lwt")],
      tolerance = 1e-10,
      info = m
    )
  }
  # By hand: b x SD_w(x) / SD_w(y), 0.1631842642 for lwt (0.1613116 with
  # the unweighted SDs of 0.14.1).
  expect_equal(
    got[["lwt"]],
    coef(fit)[["lwt"]] * .stw_sd(d$lwt, d$wf) / .stw_sd(d$bwt, d$wf),
    tolerance = 1e-10
  )
  expect_equal(got[["lwt"]], 0.1631842642, tolerance = 1e-8)
  # Weights times 10: the same table. Two lm fits: measured 1.4e-15 apart.
  fit10 <- lm(bwt ~ age + lwt + smoke + race, data = d, weights = 10 * wf)
  for (m in c("posthoc", "basic", "smart", "refit")) {
    expect_equal(.stw_beta(fit10, m), .stw_beta(fit, m), tolerance = 1e-10)
  }
  # The refit: weighted z-scores, the same weights.
  zw <- function(x) (x - weighted.mean(x, d$wf)) / .stw_sd(x, d$wf)
  r <- lm(zw(bwt) ~ zw(age) + zw(lwt) + smoke + race, data = d, weights = wf)
  got <- .stw_beta(fit, "refit")
  expect_equal(unname(got[is.finite(got)]), unname(coef(r)), tolerance = 1e-10)
})

test_that("weights all 1 give the table of the unweighted fit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .stw_data()
  d$one <- 1
  # Two computing paths (weighted and unweighted moments): measured 0
  # apart (Windows).
  for (m in c("posthoc", "refit")) {
    expect_equal(
      .stw_beta(lm(bwt ~ age + lwt + race, data = d, weights = one), m),
      .stw_beta(lm(bwt ~ age + lwt + race, data = d), m),
      tolerance = 1e-12
    )
  }
})

test_that("glm: binomial integer weights are trials, other weights follow the rule", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .stw_data()
  de <- d[rep(seq_len(nrow(d)), d$wi), ]
  f <- low ~ age + lwt + smoke + race
  fw <- glm(f, data = d, family = binomial, weights = wi)
  fe <- glm(f, data = de, family = binomial)
  # Two IRLS fits: measured 2.3e-9 apart (relative).
  for (m in c("posthoc", "basic", "smart", "refit", "pseudo")) {
    expect_equal(.stw_beta(fw, m), .stw_beta(fe, m), tolerance = 1e-6, info = m)
  }
  # By hand, trials: SD with denominator sum(w) - 1.
  sd_t <- function(x, w) {
    m <- sum(w * x) / sum(w)
    sqrt(sum(w * (x - m)^2) / (sum(w) - 1))
  }
  expect_equal(
    .stw_beta(fw, "posthoc")[["lwt"]],
    coef(fw)[["lwt"]] * sd_t(d$lwt, d$wi),
    tolerance = 1e-10
  )
  eta <- predict(fw, type = "link")
  expect_equal(
    .stw_beta(fw, "pseudo")[["lwt"]],
    coef(fw)[["lwt"]] * sd_t(d$lwt, d$wi) / sqrt(sd_t(eta, d$wi)^2 + pi^2 / 3),
    tolerance = 1e-10
  )
  # Poisson: the general rule, whatever the scale of the weights.
  fp <- glm(ptl ~ age + lwt + smoke, data = d, family = poisson, weights = wf)
  fp10 <- glm(
    ptl ~ age + lwt + smoke,
    data = d,
    family = poisson,
    weights = 10 * wf
  )
  expect_equal(
    .stw_beta(fp, "posthoc")[["age"]],
    coef(fp)[["age"]] * .stw_sd(d$age, d$wf),
    tolerance = 1e-10
  )
  # Two IRLS fits: measured 9e-16 apart.
  for (m in c("posthoc", "refit")) {
    expect_equal(.stw_beta(fp10, m), .stw_beta(fp, m), tolerance = 1e-10)
  }
  # Non-integer binomial weights follow the general rule too.
  fb <- suppressWarnings(glm(f, data = d, family = binomial, weights = wf))
  expect_equal(
    .stw_beta(fb, "posthoc")[["age"]],
    coef(fb)[["age"]] * .stw_sd(d$age, d$wf),
    tolerance = 1e-10
  )
})

# Grouped binomial data: one row per cell of age group x race x smoke.
.stw_grouped <- function() {
  d <- .stw_data()
  d$ag <- as.numeric(cut(d$age, c(0, 20, 25, 30, 50)))
  g <- stats::aggregate(
    cbind(s = low, n = 1) ~ ag + race + smoke,
    data = d,
    FUN = sum
  )
  g$f <- g$n - g$s
  ind <- g[rep(seq_len(nrow(g)), g$n), c("ag", "race", "smoke")]
  ind$low <- unlist(lapply(seq_len(nrow(g)), function(i) {
    c(rep(1, g$s[i]), rep(0, g$f[i]))
  }))
  list(g = g, ind = ind)
}

test_that("a grouped binomial fit equals its 0/1 rows: betas and RMSE", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  x <- .stw_grouped()
  # The response built beforehand: an inline cbind() or s / n is not
  # re-evaluated by "refit" (it falls back to "posthoc", as before).
  x$g$Y <- cbind(x$g$s, x$g$f)
  x$g$prop <- x$g$s / x$g$n
  fg <- glm(Y ~ ag + race + smoke, data = x$g, family = binomial)
  fp <- glm(
    prop ~ ag + race + smoke,
    data = x$g,
    family = binomial,
    weights = n
  )
  fi <- glm(low ~ ag + race + smoke, data = x$ind, family = binomial)
  # Three IRLS fits: measured 8e-12 apart.
  for (m in c("posthoc", "basic", "smart", "refit", "pseudo")) {
    expect_equal(.stw_beta(fg, m), .stw_beta(fi, m), tolerance = 1e-6, info = m)
    expect_equal(.stw_beta(fp, m), .stw_beta(fi, m), tolerance = 1e-6, info = m)
  }
  # RMSE over the trials: sum of s (1 - p)^2 + f p^2 over sum(s + f).
  p <- fitted(fg)
  by_hand <- sqrt(
    sum(x$g$s * (1 - p)^2 + x$g$f * p^2) / sum(x$g$n)
  )
  expect_equal(.stw_fit_rmse(fg), by_hand, tolerance = 1e-10)
  expect_equal(.stw_fit_rmse(fp), by_hand, tolerance = 1e-10)
  # The 0/1 fit against the grouped one: measured 8e-14 apart.
  expect_equal(.stw_fit_rmse(fi), by_hand, tolerance = 1e-6)
})

test_that("RMSE: sqrt(sum(w e^2) / sum(w)), the rows repeated for integer weights", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .stw_data()
  fit <- lm(bwt ~ age + lwt + smoke + race, data = d, weights = wf)
  e <- residuals(fit)
  # 665.9652 (673.2470 unweighted, the value of 0.14.1).
  expect_equal(
    .stw_fit_rmse(fit),
    sqrt(sum(d$wf * e^2) / sum(d$wf)),
    tolerance = 1e-10
  )
  expect_equal(
    .stw_fit_rmse(update(fit, weights = 10 * wf)),
    .stw_fit_rmse(fit),
    tolerance = 1e-10
  )
  de <- d[rep(seq_len(nrow(d)), d$wi), ]
  expect_equal(
    .stw_fit_rmse(lm(bwt ~ age + lwt + smoke + race, data = d, weights = wi)),
    .stw_fit_rmse(lm(bwt ~ age + lwt + smoke + race, data = de)),
    tolerance = 1e-10
  )
  expect_equal(
    .stw_fit_rmse(glm(
      ptl ~ age + lwt,
      data = d,
      family = poisson,
      weights = wi
    )),
    .stw_fit_rmse(glm(ptl ~ age + lwt, data = de, family = poisson)),
    tolerance = 1e-6
  )
})

test_that("rows of weight 0 count nowhere under weights other than 1", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- .stw_data()
  d$wf[c(3, 40, 77, 150)] <- 0
  d$wi[c(3, 40, 77, 150)] <- 0
  dD <- d[d$wf > 0, ]
  for (m in c("posthoc", "refit")) {
    expect_equal(
      .stw_beta(lm(bwt ~ age + lwt + race, data = d, weights = wf), m),
      .stw_beta(lm(bwt ~ age + lwt + race, data = dD, weights = wf), m),
      tolerance = 1e-10
    )
  }
  # Two IRLS fits: measured 0 apart (Windows).
  for (m in c("posthoc", "refit", "pseudo")) {
    expect_equal(
      .stw_beta(
        glm(low ~ age + lwt, data = d, family = binomial, weights = wi),
        m
      ),
      .stw_beta(
        glm(low ~ age + lwt, data = dD, family = binomial, weights = wi),
        m
      ),
      tolerance = 1e-8
    )
  }
  expect_equal(
    .stw_fit_rmse(lm(bwt ~ age + lwt, data = d, weights = wf)),
    .stw_fit_rmse(lm(bwt ~ age + lwt, data = dD, weights = wf)),
    tolerance = 1e-10
  )
})

test_that("glmer refit under weights of 0 and 1: the rows of weight 1", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  ind <- .stw_grouped()$ind
  ind$z <- rep(c(1, 1, 0), length.out = nrow(ind))
  f <- low ~ ag + smoke + (1 | race)
  fz <- lme4::glmer(f, data = ind, family = binomial, weights = z)
  fd <- lme4::glmer(f, data = ind[ind$z > 0, ], family = binomial)
  # Two optimizer runs on the same rows: measured 0 apart.
  expect_equal(.stw_beta(fz, "refit"), .stw_beta(fd, "refit"), tolerance = 1e-6)
})

test_that("glmmTMB refit under weights: weighted z-scores", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  ss <- lme4::sleepstudy
  set.seed(4)
  ss$w <- round(stats::runif(nrow(ss), 0.5, 2), 2)
  fit <- glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = ss,
    weights = w
  )
  zw <- function(x) (x - weighted.mean(x, ss$w)) / .stw_sd(x, ss$w)
  z <- ss
  z$Days <- zw(ss$Days)
  z$Reaction <- zw(ss$Reaction)
  oracle <- glmmTMB::fixef(glmmTMB::glmmTMB(
    Reaction ~ Days + (1 | Subject),
    data = z,
    weights = w
  ))$cond
  expect_equal(
    .stw_beta(fit, "refit")[names(oracle)],
    oracle,
    tolerance = 1e-6,
    ignore_attr = TRUE
  )
})

test_that("ame_type = 'sd' steps by the weighted SD, in both AME engines", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  d <- .stw_data()
  sa <- .stw_sd(d$age, d$wf)
  sl <- .stw_sd(d$lwt, d$wf)
  # Neither table raises a warning (measured 2026-12-19).
  ame <- function(fit) {
    l <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      ame_type = "sd",
      output = "long"
    ))
    l <- l[l$estimate_type == "ame" & l$term %in% c("age", "lwt"), ]
    stats::setNames(l$estimate, l$term)[c("age", "lwt")]
  }
  # lm: the slope times the weighted SD, by hand.
  fl <- lm(bwt ~ age + lwt + smoke, data = d, weights = wf)
  expect_equal(
    unname(ame(fl)),
    unname(coef(fl)[c("age", "lwt")] * c(sa, sl)),
    tolerance = 1e-10
  )
  # glm: marginaleffects called alone with the same numeric step.
  fg <- suppressWarnings(glm(
    low ~ age + lwt + smoke,
    data = d,
    family = binomial,
    weights = wf
  ))
  # Estimates only: an AME standard error comes from a numerical Jacobian.
  me <- marginaleffects::avg_comparisons(
    marginaleffects::set_modeldata(fg, d),
    newdata = d,
    variables = list(
      age = function(x) data.frame(lo = x, hi = x + sa),
      lwt = function(x) data.frame(lo = x, hi = x + sl)
    ),
    wts = d$wf
  )
  expect_equal(
    unname(ame(fg)),
    me$estimate[match(c("age", "lwt"), me$term)],
    tolerance = 1e-8
  )
})

test_that("ame_type = 'sd' counts the trials when every row has as many", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  # Ten trials a row are no weights for an average, and they are for the
  # N - 1 of the SD: 600 trials, not 60 rows.
  withr::local_seed(2)
  g <- data.frame(x = stats::rnorm(60, 50, 17))
  g$k <- stats::rbinom(60, 10, stats::plogis(-2 + 0.04 * g$x))
  long <- g[rep(seq_len(60), each = 10), ]
  long$z <- as.integer(rep(1:10, 60) <= long$k)
  ame <- function(fit) {
    l <- as.data.frame(suppressWarnings(table_regression(
      fit,
      show_columns = c("b", "ame"),
      ame_type = "sd",
      output = "long"
    )))
    l$estimate[l$estimate_type == "ame" & l$term == "x"]
  }
  expect_equal(
    ame(stats::glm(cbind(k, 10 - k) ~ x, stats::binomial(), g)),
    ame(stats::glm(z ~ x, stats::binomial(), long)),
    tolerance = 1e-6
  )
})

test_that("ame_type = 'sd' of a grouped binomial fit equals that of its 0/1 rows", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects")
  x <- .stw_grouped()
  x$g$Y <- cbind(x$g$s, x$g$f)
  # The one warning these tables raise: data.table's setDT() on the matrix
  # response of the grouped glm, inside marginaleffects (unclassed, and
  # translated: matched on the function name).
  ame <- function(fit, ...) {
    l <- withCallingHandlers(
      as.data.frame(table_regression(
        fit,
        show_columns = c("b", "ame", "ame_se"),
        ame_type = "sd",
        output = "long",
        ...
      )),
      warning = function(w) {
        if (grepl("setDT", conditionMessage(w), fixed = TRUE)) {
          invokeRestart("muffleWarning")
        }
      }
    )
    l[l$estimate_type == "ame" & l$term == "ag", c("estimate", "std.error")]
  }
  fg <- glm(Y ~ ag + race + smoke, data = x$g, family = binomial)
  fi <- glm(low ~ ag + race + smoke, data = x$ind, family = binomial)
  # The step is the SD of the trials, that of the 0/1 rows.
  st <- .reg_wmoments(x$g$ag, x$g$n, trials = TRUE)[["sd"]]
  expect_equal(st, sd(x$ind$ag), tolerance = 1e-12)
  # Two IRLS fits: measured 1.2e-11 apart (relative).
  expect_equal(ame(fg)$estimate, ame(fi)$estimate, tolerance = 1e-6)
  # The standard error, from marginaleffects called on the same object.
  # newdata without the matrix response, which data.table warns about.
  me <- marginaleffects::avg_comparisons(
    marginaleffects::set_modeldata(fg, x$g),
    newdata = x$g[c("ag", "race", "smoke")],
    variables = list(ag = function(v) data.frame(lo = v, hi = v + st)),
    wts = x$g$n
  )
  expect_equal(
    unlist(ame(fg)),
    c(me$estimate, me$std.error),
    tolerance = 1e-8,
    ignore_attr = TRUE
  )
  # Mixed fits, under each ame_re. Measured 2e-8 apart for glmer (two
  # optimizer runs), 1e-15 for glmmTMB.
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  gr <- lme4::glmer(Y ~ ag + smoke + (1 | race), data = x$g, family = binomial)
  ir <- lme4::glmer(low ~ ag + smoke + (1 | race), x$ind, family = binomial)
  tg <- glmmTMB::glmmTMB(Y ~ ag + smoke + (1 | race), x$g, family = binomial)
  ti <- glmmTMB::glmmTMB(
    low ~ ag + smoke + (1 | race),
    x$ind,
    family = binomial
  )
  for (re in c("marginal", "conditional", "zero")) {
    expect_equal(
      ame(gr, ame_re = re)$estimate,
      ame(ir, ame_re = re)$estimate,
      tolerance = 1e-5,
      info = re
    )
    expect_equal(
      ame(tg, ame_re = re)$estimate,
      ame(ti, ame_re = re)$estimate,
      tolerance = 1e-5,
      info = re
    )
  }
})

test_that("binomial RMSE: the trials term for grouped rows only, with or without fit$y", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  x <- .stw_grouped()
  x$g$Y <- cbind(x$g$s, x$g$f)
  fg <- glm(Y ~ ag + race + smoke, data = x$g, family = binomial)
  fy <- glm(Y ~ ag + race + smoke, data = x$g, family = binomial, y = FALSE)
  expect_null(fy$y)
  expect_equal(.stw_fit_rmse(fy), .stw_fit_rmse(fg), tolerance = 1e-10)
  # A continuous proportion: the weighted residuals alone, whatever the
  # weights.
  d <- .stw_data()
  set.seed(9)
  d$pr <- stats::runif(nrow(d))
  for (w in c("wf", "wi")) {
    d$w <- d[[w]]
    ff <- glm(pr ~ age + lwt, data = d, family = quasibinomial, weights = w)
    e <- residuals(ff, type = "response")
    expect_equal(
      .stw_fit_rmse(ff),
      sqrt(sum(d$w * e^2) / sum(d$w)),
      tolerance = 1e-10,
      info = w
    )
  }
})

test_that("glmmTMB cbind() with weights: the product, as rows repeated", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("glmmTMB")
  x <- .stw_grouped()
  g <- x$g
  g$Y <- cbind(g$s, g$f)
  set.seed(3)
  g$k <- sample(1:3, nrow(g), replace = TRUE)
  gk <- g[rep(seq_len(nrow(g)), g$k), ]
  # glmmTMB multiplies the log-likelihood by the weights: a row of weight
  # k is k copies of the row.
  tw <- glmmTMB::glmmTMB(
    Y ~ ag + smoke + (1 | race),
    data = g,
    family = binomial,
    weights = k
  )
  tr <- glmmTMB::glmmTMB(Y ~ ag + smoke + (1 | race), gk, family = binomial)
  expect_equal(as.numeric(logLik(tw)), as.numeric(logLik(tr)), tolerance = 1e-6)
  # Two optimizer runs: measured 1.5e-16 apart. Neither raises a warning
  # (measured 2026-12-19).
  expect_equal(
    .stw_beta(tw, "refit"),
    .stw_beta(tr, "refit"),
    tolerance = 1e-6
  )
})

test_that("the weights of a Bayesian fit without trials are not trials", {
  skip_on_cran()
  # Its trials: test-bayes_trials.R.
  fit <- structure(list(), class = c("stanreg", "glm", "lm"))
  expect_false(.reg_trials_weights(fit, 1:3))
})
