# The AME of a fit made inside a function, the AME of a fixest GLM with
# fixed effects, the offset AME of a polr on the rows of the fit, and
# the standardized coefficients of a weighted Gaussian brms fit
# (dev/decisions/2026-12-18-lignes-ame-suite.md).

# The long table of a fit with its B and AME rows, and the warnings it
# raised (muffled).
raf_long <- function(fit, ...) {
  msgs <- character()
  lo <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "se", "ame", "ame_se", "ame_ci", "ame_p"),
      output = "long",
      ...
    )),
    warning = function(w) {
      if (inherits(w, "spicy_fallback")) {
        msgs <<- c(msgs, conditionMessage(w))
      }
      invokeRestart("muffleWarning")
    }
  )
  attr(lo, "fallback") <- msgs
  lo
}

raf_ame <- function(lo, term, col = "estimate") {
  lo[[col]][lo$estimate_type == "ame" & lo$term == term]
}

# The standard error marginaleffects gives for the AME of one variable,
# called alone on the data given (attached to the fit, as marginaleffects
# asks when the data are not in the workspace). It is a numerical
# derivative: a value written here from one platform is more than 1e-4
# away on another.
raf_me_se <- function(fit, data, variable) {
  me <- as.data.frame(marginaleffects::avg_slopes(
    marginaleffects::set_modeldata(fit, data),
    newdata = data
  ))
  me$std.error[me$term == variable]
}

# Every numeric column of two long tables, row by row: the estimates
# to `tolerance`, the inference columns (SE, interval, statistic, p) to
# `tol_inf`. Two fits of a class estimated by an optimizer (polr, glm,
# zeroinfl) stop 1e-6 apart off Windows and their inference columns
# follow to 5e-4: 1e-6 and 1e-3 for them; 1e-8 for a closed form.
raf_same <- function(a, b, tolerance = 1e-8, tol_inf = tolerance) {
  expect_identical(
    paste(a$estimate_type, a$term),
    paste(b$estimate_type, b$term)
  )
  expect_true(any(a$estimate_type == "ame" & !is.na(a$estimate)))
  num <- names(a)[vapply(a, is.numeric, logical(1))]
  for (cn in num) {
    tol <- if (cn %in% c("estimate", "df")) tolerance else tol_inf
    expect_equal(a[[cn]], b[[cn]], tolerance = tol, info = cn)
  }
}

raf_cig <- function() {
  e <- new.env()
  utils::data("CigarettesSW", package = "AER", envir = e)
  cg <- e$CigarettesSW
  cg$rprice <- cg$price / cg$cpi
  cg$rincome <- cg$income / cg$population / cg$cpi
  cg
}

# ---- 1. Data read where the formula was written ----------------------------

test_that("ivreg and iv_robust fitted in a function ignore a global object of the same name", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("estimatr")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  nm <- "d_ame_followup"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  bw <- MASS::birthwt
  # The global object: other rows. insight looked there and the AME was
  # refused as if the data had been modified (0.14.1 averaged over it:
  # 4.4614 for log(lwt)).
  assign(nm, bw[1:150, ], envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  f_iv <- function(d_ame_followup) {
    AER::ivreg(
      bwt ~ log(lwt) * age + smoke | I(lwt^2) * age + smoke,
      data = d_ame_followup
    )
  }
  f_ir <- function(d_ame_followup) {
    estimatr::iv_robust(
      bwt ~ log(lwt) * age + smoke | I(lwt^2) * age + smoke,
      data = d_ame_followup
    )
  }
  g_iv <- AER::ivreg(
    bwt ~ log(lwt) * age + smoke | I(lwt^2) * age + smoke,
    data = bw
  )
  g_ir <- estimatr::iv_robust(
    bwt ~ log(lwt) * age + smoke | I(lwt^2) * age + smoke,
    data = bw
  )
  loc <- raf_long(f_iv(bw))
  expect_length(attr(loc, "fallback"), 0L)
  raf_same(loc, raf_long(g_iv))
  loc_r <- raf_long(f_ir(bw))
  expect_length(attr(loc_r, "fallback"), 0L)
  raf_same(loc_r, raf_long(g_ir))
  # marginaleffects::avg_slopes(g_iv, newdata = bw) and the same for
  # g_ir, called alone (marginaleffects 1.0.0): the AME of the slope in
  # lwt and in age. The estimates are centered differences of
  # predictions: 1e-7.
  expect_equal(raf_ame(loc, "log(lwt)"), 4.73574505182, tolerance = 1e-7)
  expect_equal(raf_ame(loc, "age"), 8.29780167855, tolerance = 1e-7)
  expect_equal(raf_ame(loc_r, "log(lwt)"), 4.73574505181, tolerance = 1e-7)
  # The SE of the age AME of each fit, against the same call made here.
  expect_equal(
    raf_ame(loc, "age", "std.error"),
    raf_me_se(g_iv, bw, "age"),
    tolerance = 1e-8
  )
  expect_equal(
    raf_ame(loc_r, "age", "std.error"),
    raf_me_se(g_ir, bw, "age"),
    tolerance = 1e-8
  )
})

test_that("a formula object fitted in a function on a global name: the warning names both causes", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  skip_if_not_installed("MASS")
  nm <- "d_ame_followup2"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  bw <- MASS::birthwt
  assign(nm, bw[1:150, ], envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  # The formula is written in the workspace: its environment is not the
  # frame of the fit, and the data of the call cannot be found again.
  fm <- stats::as.formula(
    "bwt ~ log(lwt) + smoke | I(lwt^2) + smoke",
    env = globalenv()
  )
  f <- function(d_ame_followup2) AER::ivreg(fm, data = d_ame_followup2)
  lo <- raf_long(f(bw))
  expect_false(any(lo$estimate_type == "ame" & !is.na(lo$estimate)))
  msg <- attr(lo, "fallback")
  expect_length(msg, 1L)
  expect_match(msg, "formula written outside it", fixed = TRUE)
  expect_match(msg, "write the formula in the call", fixed = TRUE)
  # The remedy: the formula written in the call.
  f2 <- function(d_ame_followup2) {
    AER::ivreg(
      bwt ~ log(lwt) + smoke | I(lwt^2) + smoke,
      data = d_ame_followup2
    )
  }
  lo2 <- raf_long(f2(bw))
  expect_length(attr(lo2, "fallback"), 0L)
  raf_same(
    lo2,
    raf_long(AER::ivreg(bwt ~ log(lwt) + smoke | I(lwt^2) + smoke, data = bw))
  )
})

# ---- 2. A local fit with a transformed predictor ---------------------------

test_that("a local IV fit whose instrument is a transformation has its AME", {
  skip_on_cran()
  skip_if_not_installed("AER")
  skip_if_not_installed("estimatr")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  cg <- raf_cig()
  # `tax` and `cpi` enter only through I(tax / cpi): insight found the
  # data nowhere, and the model frame does not give them back.
  loc_iv <- (function() {
    dd <- cg
    AER::ivreg(
      log(packs) ~ log(rprice) + log(rincome) | log(rincome) + I(tax / cpi),
      data = dd
    )
  })()
  loc_ir <- (function() {
    dd <- cg
    estimatr::iv_robust(
      log(packs) ~ log(rprice) + log(rincome) | log(rincome) + I(tax / cpi),
      data = dd
    )
  })()
  g_iv <- AER::ivreg(
    log(packs) ~ log(rprice) + log(rincome) | log(rincome) + I(tax / cpi),
    data = cg
  )
  g_ir <- estimatr::iv_robust(
    log(packs) ~ log(rprice) + log(rincome) | log(rincome) + I(tax / cpi),
    data = cg
  )
  a <- raf_long(loc_iv)
  expect_length(attr(a, "fallback"), 0L)
  raf_same(a, raf_long(g_iv))
  b <- raf_long(loc_ir)
  expect_length(attr(b, "fallback"), 0L)
  raf_same(b, raf_long(g_ir))
  # marginaleffects::avg_slopes(g_iv, newdata = cg), called alone
  # (marginaleffects 1.0.0).
  expect_equal(raf_ame(a, "log(rprice)"), -0.0117324149180, tolerance = 1e-7)
  expect_equal(raf_ame(a, "log(rincome)"), 0.0195484814464, tolerance = 1e-7)
  # The SE of the price AME of each fit, against the same call made here.
  expect_equal(
    raf_ame(a, "log(rprice)", "std.error"),
    raf_me_se(g_iv, cg, "rprice"),
    tolerance = 1e-8
  )
  expect_equal(
    raf_ame(b, "log(rprice)", "std.error"),
    raf_me_se(g_ir, cg, "rprice"),
    tolerance = 1e-8
  )
})

test_that("data found nowhere: the warning says so and the remedy works", {
  skip_on_cran()
  skip_if_not_installed("estimatr")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  cg <- raf_cig()
  cg$st <- as.character(cg$state)
  fm <- stats::as.formula(
    "log(packs) ~ log(rprice) + log(rincome) + year",
    env = globalenv()
  )
  loc <- (function() {
    dd <- cg
    estimatr::lm_robust(fm, data = dd, clusters = st)
  })()
  lo <- raf_long(loc)
  expect_false(any(lo$estimate_type == "ame" & !is.na(lo$estimate)))
  msg <- attr(lo, "fallback")
  expect_length(msg, 1L)
  expect_match(
    msg,
    "`dd`, are found neither where its formula was written nor in the workspace",
    fixed = TRUE
  )
  expect_no_match(msg, "newdata", fixed = TRUE)
  # The remedy: the formula written in the call.
  loc2 <- (function() {
    dd <- cg
    estimatr::lm_robust(
      log(packs) ~ log(rprice) + log(rincome) + year,
      data = dd,
      clusters = st
    )
  })()
  g <- estimatr::lm_robust(
    log(packs) ~ log(rprice) + log(rincome) + year,
    data = cg,
    clusters = st
  )
  lo2 <- raf_long(loc2)
  expect_length(attr(lo2, "fallback"), 0L)
  raf_same(lo2, raf_long(g))
})

test_that("the helpers of the data of the call give up when they cannot match the fit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nlme")
  bw <- MASS::birthwt
  # A formula object, a formula written in the call, a fit without call.
  # The name is put in the call by hand: R-devel writes the formula
  # itself in the call of `lm(fm)`.
  fm <- bwt ~ age
  fit_fm <- lm(bwt ~ age, data = bw)
  fit_fm$call$formula <- quote(fm)
  expect_true(.ame_formula_is_object(fit_fm))
  expect_false(.ame_formula_is_object(lm(bwt ~ age, data = bw)))
  expect_false(.ame_formula_is_object(structure(list(), class = "nocall")))
  # A model function whose first argument has another name (`model` for
  # gls): the formula is read by its position in the call.
  expect_true(.ame_formula_is_object(nlme::gls(fm, data = bw)))
  expect_false(.ame_formula_is_object(nlme::gls(bwt ~ age, data = bw)))
  # Fitted in a function: the data of its frame, on the rows of the fit.
  f <- function(dd) lm(bwt ~ age, data = dd, subset = age > 20)
  fit <- f(bw)
  got <- .ame_formula_env_data(fit)
  expect_identical(rownames(got), rownames(fit$model))
  # The object of the call no longer holds the rows of the fit.
  e <- environment(fit$terms)
  assign("dd", bw[1:10, ], envir = e)
  expect_null(.ame_formula_env_data(fit))
  # It is no data frame.
  assign("dd", 1:3, envir = e)
  expect_null(.ame_formula_env_data(fit))
  # A call without `data`, and data found where the formula was written.
  expect_null(.ame_call_data_lost(lm(bw$bwt ~ bw$age)))
  assign("dd", bw, envir = e)
  expect_null(.ame_call_data_lost(fit))
  rm("dd", envir = e)
  expect_identical(.ame_call_data_lost(fit), "dd")
})

# ---- 3. fixest GLM with fixed effects --------------------------------------

test_that("the AME of a feglm or fepois with fixed effects stays refused", {
  skip_on_cran()
  skip_if_not_installed("fixest")
  skip_if_not_installed("AER")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  e <- new.env()
  utils::data("CPS1985", package = "AER", envir = e)
  cp <- e$CPS1985
  cp$un <- as.integer(cp$union == "yes")
  cp$hrs <- round(cp$wage * 4)
  fits <- list(
    fixest::feglm(
      un ~ education + experience | region,
      data = cp,
      family = binomial()
    ),
    fixest::fepois(hrs ~ education + experience | region, data = cp)
  )
  for (fit in fits) {
    # Sentinel: marginaleffects 1.0.0 refuses it, as it cannot carry the
    # uncertainty of the fixed effects. Since 0.15 the request is refused
    # as for every class without an AME (0.14.1 dropped the column with
    # a warning).
    me_ok <- tryCatch(
      is.data.frame(as.data.frame(marginaleffects::avg_slopes(fit))),
      error = function(e) FALSE
    )
    if (me_ok) {
      skip(paste(
        "marginaleffects now computes the AME of a fixest GLM with fixed",
        "effects: lift the refusal of supports$ame in",
        "R/regression_frame_fixest.R and its hint in table_regression()."
      ))
    }
    err <- expect_error(
      table_regression(fit, show_columns = c("b", "ame")),
      class = "spicy_invalid_input"
    )
    expect_match(conditionMessage(err), "refuses a fixest GLM", fixed = TRUE)
    # Without the AME the table is the same as before.
    lo <- as.data.frame(table_regression(fit, output = "long"))
    b <- lo[lo$estimate_type == "B", ]
    expect_equal(
      b$estimate[match(names(stats::coef(fit)), b$term)],
      unname(stats::coef(fit)),
      tolerance = 1e-10
    )
  }
})

# ---- 4. Offset AME of a polr on the rows of the fit ------------------------

raf_polr_data <- function() {
  bw <- MASS::birthwt
  bw$ord <- cut(
    bw$bwt,
    c(0, 2500, 3000, 3500, 6000),
    ordered_result = TRUE
  )
  bw$off <- 0.3 * log(bw$lwt)
  bw$w <- rep(c(1, 2, 3, 1), length.out = nrow(bw))
  # Zero weight on the oldest and the youngest mother: rows that are
  # not observations of the model, and that set the range of age.
  bw$w[c(which.max(bw$age), which.min(bw$age))] <- 0
  # A missing value outside the model.
  bw$other <- bw$ptl
  bw$other[c(10, 11)] <- NA
  bw
}

test_that("the offset AME of a polr is taken on the rows of positive weight", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  bw <- raf_polr_data()
  bw$age[c(4, 30)] <- NA
  clean <- bw[!is.na(bw$age) & bw$w > 0 & bw$ftv < 3, ]
  z <- MASS::polr(
    ord ~ age + lwt + smoke + offset(off),
    data = bw,
    subset = ftv < 3,
    weights = w,
    na.action = na.exclude,
    Hess = TRUE
  )
  d <- MASS::polr(
    ord ~ age + lwt + smoke + offset(off),
    data = clean,
    weights = w,
    Hess = TRUE
  )
  # The step of the slope was set on the range of age over every row,
  # zero weights included: SE 2.5e-7 (relative) from the refit.
  for (type in c("slope", "sd")) {
    a <- raf_long(z, ame_type = type)
    expect_length(attr(a, "fallback"), 0L)
    raf_same(a, raf_long(d, ame_type = type), 1e-6, 1e-3)
  }
  # By hand on the clean rows: dP(Y = j)/d age = -b (f(z_j - eta) -
  # f(z_{j-1} - eta)), f the logistic density, averaged with the
  # weights. The table takes a centered difference: 1e-6.
  eta <- drop(
    stats::model.matrix(~ age + lwt + smoke, clean)[, -1L] %*% stats::coef(d)
  ) +
    clean$off
  dens <- cbind(0, sapply(d$zeta, function(q) stats::dlogis(q - eta)), 0)
  dp <- -(dens[, -1L] - dens[, -ncol(dens)]) * stats::coef(d)[["age"]]
  hand <- colSums(clean$w * dp) / sum(clean$w)
  a <- raf_long(z)
  expect_equal(raf_ame(a, "age"), unname(hand), tolerance = 1e-6)
})

test_that("a polr subset by a vector local to a function has its AME on its rows", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  bw <- raf_polr_data()
  # insight cannot evaluate `keep` and returned every row: the AME was
  # refused as if the data had changed (0.14.1 averaged over the 189
  # rows: 0.3 % off for the offset fit, 0.9 % without offset).
  f <- function(dat) {
    keep <- dat$ftv < 3
    MASS::polr(
      ord ~ age + smoke + offset(off),
      data = dat,
      subset = keep,
      Hess = TRUE
    )
  }
  f0 <- function(dat) {
    keep <- dat$ftv < 3
    MASS::polr(ord ~ age + smoke, data = dat, subset = keep, Hess = TRUE)
  }
  sub <- bw[bw$ftv < 3, ]
  a <- raf_long(f(bw))
  expect_length(attr(a, "fallback"), 0L)
  raf_same(
    a,
    raf_long(MASS::polr(
      ord ~ age + smoke + offset(off),
      data = sub,
      Hess = TRUE
    )),
    1e-6,
    1e-3
  )
  a0 <- raf_long(f0(bw))
  expect_length(attr(a0, "fallback"), 0L)
  raf_same(
    a0,
    raf_long(MASS::polr(ord ~ age + smoke, data = sub, Hess = TRUE)),
    1e-6,
    1e-3
  )
})

test_that("lm and glm subset by a vector local to a function have their AME", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  bw <- MASS::birthwt
  sub <- bw[bw$ftv < 3, ]
  # The same reading as the polr above (0.14.1 averaged the lm over the
  # 189 rows: 1.2 % off on the AME of age).
  f_lm <- function(dat) {
    keep <- dat$ftv < 3
    lm(bwt ~ age * lwt + smoke, data = dat, subset = keep)
  }
  f_glm <- function(dat) {
    keep <- dat$ftv < 3
    glm(low ~ age * lwt + smoke, data = dat, subset = keep, family = binomial())
  }
  a <- raf_long(f_lm(bw))
  expect_length(attr(a, "fallback"), 0L)
  d_lm <- lm(bwt ~ age * lwt + smoke, data = sub)
  raf_same(a, raf_long(d_lm))
  # By hand: b_age + b_age:lwt times the mean of lwt on the 177 rows.
  b <- stats::coef(d_lm)
  expect_equal(
    raf_ame(a, "age"),
    unname(b["age"] + b["age:lwt"] * mean(sub$lwt)),
    tolerance = 1e-8
  )
  g <- raf_long(f_glm(bw))
  expect_length(attr(g, "fallback"), 0L)
  raf_same(
    g,
    raf_long(glm(low ~ age * lwt + smoke, data = sub, family = binomial())),
    1e-6,
    1e-3
  )
})

test_that("zeroinfl fitted in a function ignores a global object of the same name", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  skip_if_not_installed("MASS")
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  nm <- "d_ame_followup3"
  skip_if(exists(nm, envir = globalenv(), inherits = FALSE))
  bw <- MASS::birthwt
  bw$cnt <- bw$ptl + bw$ftv
  assign(nm, bw[1:150, ], envir = globalenv())
  withr::defer(rm(list = nm, envir = globalenv()))
  # The terms of a zeroinfl fit take the frame of pscl::zeroinfl(); its
  # stored formula keeps the frame of the call.
  f <- function(d_ame_followup3) {
    pscl::zeroinfl(cnt ~ age + lwt | 1, data = d_ame_followup3)
  }
  a <- raf_long(f(bw))
  expect_length(attr(a, "fallback"), 0L)
  raf_same(
    a,
    raf_long(pscl::zeroinfl(cnt ~ age + lwt | 1, data = bw)),
    1e-6,
    1e-3
  )
})

# ---- 7. Weighted Gaussian brms fit: the response of `y | weights(w)` -------

test_that("brmsfit: a weighted Gaussian fit has its standardized coefficients", {
  skip_on_cran()
  .skip_unless_local_stan()
  skip_if_not_installed("brms")
  skip_if_not_installed("posterior")
  skip_if_not_installed("MASS")
  fit <- .stan_cached_fit(
    "brms_gaussian_weights",
    .STAN_CACHE_PKGS_BRMS,
    function() {
      d <- MASS::birthwt
      d$w <- rep(c(0.5, 1, 1.5, 2), length.out = nrow(d))
      brms::brm(
        bwt | weights(w) ~ age + lwt,
        data = d,
        family = stats::gaussian(),
        seed = 17,
        chains = 1,
        iter = 2000,
        refresh = 0,
        silent = 2,
        backend = "rstan"
      )
    }
  )
  # insight::find_response() names the weights too (`bwt`, `w`, insight
  # 1.8.0), and the betas were refused as if the response could not be
  # recovered.
  d <- MASS::birthwt
  sf <- .stan_beta_scale_factors(fit, c("(Intercept)", "age", "lwt"), "posthoc")
  expect_equal(sf[2:3], c(sd(d$age), sd(d$lwt)) / sd(d$bwt))
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "beta"),
    standardized = "posthoc",
    output = "long"
  ))
  draws <- as.matrix(fit)
  beta <- lo$estimate[lo$estimate_type == "beta"]
  names(beta) <- lo$term[lo$estimate_type == "beta"]
  # The posterior median of the draws times sd(x) / sd(y), by hand.
  expect_equal(
    beta[["age"]],
    stats::median(draws[, "b_age"] * sd(d$age) / sd(d$bwt)),
    tolerance = 1e-8
  )
  expect_equal(
    beta[["lwt"]],
    stats::median(draws[, "b_lwt"] * sd(d$lwt) / sd(d$bwt)),
    tolerance = 1e-8
  )
})
