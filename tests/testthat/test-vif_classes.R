# The reading of the variance inflation factor in every class of the
# registry (`show_columns = "vif"`, R/regression_vif.R), beside the
# classes of test-vif.R. The value of a class is checked against a package
# that reads the class right, else against a computation written here from
# the accessors of the fit; a class without VIF, against its reason.

# Two correlated numeric predictors, a factor, an instrument, a panel and
# an outcome of each type.
.vc_data <- function() {
  withr::with_seed(77, {
    n <- 240L
    x <- stats::rnorm(n)
    z <- 0.8 * x + 0.6 * stats::rnorm(n)
    g <- cut(x + stats::rnorm(n), 4L, labels = c("a", "b", "c", "d"))
    id <- factor(rep_len(1:8, n))
    lp <- 0.4 *
      x -
      0.3 * z +
      c(0, 0.2, 0.4, 0.1)[g] +
      rep_len(stats::rnorm(8L, sd = 0.4), n)
    y <- lp + stats::rnorm(n)
    data.frame(
      x = x,
      z = z,
      g = g,
      id = id,
      t = rep(1:30, each = 8L),
      visit = factor(rep(1:3, each = 80L)),
      subject = factor(rep(1:80, 3L)),
      iv = x + stats::rnorm(n),
      w = rep(1:3, 80L),
      y = y,
      pos = pmax(y, 0),
      prop = stats::plogis(y) * 0.98 + 0.01,
      bin = as.integer(lp + stats::rlogis(n) > 0),
      count = stats::rnbinom(n, mu = exp(0.5 + 0.5 * lp), size = 2),
      ord = cut(
        lp + stats::rlogis(n),
        c(-Inf, -1, 1, Inf),
        labels = c("low", "mid", "high"),
        ordered_result = TRUE
      ),
      time = stats::rexp(n, exp(0.5 * lp)),
      event = stats::rbinom(n, 1L, 0.8)
    )
  })
}

# The classes with a VIF tested in this file; those of test-vif.R; and the
# classes refused, with the reason.
.vc_open <- c(
  "brglmFit",
  "logistf",
  "flic",
  "flac",
  "betareg",
  "zeroinfl",
  "hurdle",
  "gls",
  "clmm",
  "tobit",
  "mmrm",
  "geeglm",
  "ols",
  "lrm",
  "Glm",
  "cph",
  "lm_robust",
  "rlm",
  "lmrob",
  "rq",
  "glmrob",
  "ivreg",
  "rivreg",
  "iv_robust",
  "fixest",
  "plm",
  "flexsurvreg",
  "selection"
)
.vc_open_first <- c(
  "lm",
  "glm",
  "negbin",
  "lmerMod",
  "glmerMod",
  "glmmTMB",
  "lme",
  "polr",
  "clm",
  "coxph",
  "survreg"
)
.vc_refused <- c(
  nls = "its parameters are not the coefficients of predictors",
  gam = "`mgcv::concurvity()` measures",
  multinom = "one set of coefficients per category",
  mblogit = "one set of coefficients per category",
  mlogit = "one coefficient per alternative",
  vglm = "one coefficient per linear predictor",
  pvgam = "one coefficient per linear predictor",
  svyglm = "not computed for a survey design",
  svyolr = "not computed for a survey design",
  svycoxph = "not computed for a survey design",
  stanreg = "not computed from a posterior",
  brmsfit = "not computed from a posterior"
)

.vc_rows <- function(tbl) {
  td <- as.data.frame(broom::tidy(tbl))
  td[td$estimate_type == "vif", ]
}

# The values of `terms` in the table of `fit`, whose printed row of x and
# header of g carry them.
.vc_at <- function(fit, terms = c("x", "z", "gc")) {
  tbl <- table_regression(fit, show_columns = c("b", "vif"))
  r <- .vc_rows(tbl)
  expect_true(all(terms %in% r$term))
  out <- r$estimate[match(terms, r$term)]
  shown <- capture.output(print(tbl))
  last <- function(rx) {
    sub("^.* ", "", trimws(grep(rx, shown, value = TRUE)[1L]))
  }
  expect_identical(last("^ x "), formatC(out[1L], format = "f", digits = 2L))
  if ("gc" %in% terms) {
    expect_identical(
      last("^ g: "),
      formatC(out[match("gc", terms)], format = "f", digits = 2L)
    )
  }
  # Far enough from 1 for the comparison to mean something.
  expect_gt(out[1L], 1.5)
  out
}

# By hand, from the covariance `V` of the coefficients, the intercept and
# the other parameters out: `cols`, the columns of each term.
.vc_hand <- function(V, cols = list(1L, 2L, 3:5)) {
  R <- unname(stats::cov2cor(as.matrix(V)))
  block <- function(j) det(R[j, j, drop = FALSE])
  vapply(
    cols,
    function(i) (block(i) * block(-i) / det(R))^(1 / length(i)),
    numeric(1)
  )
}

# 1 / (1 - R2) of the weighted regression of the column `j` of `X` on the
# others, with an intercept unless the columns are centered already.
.vc_r2 <- function(X, j, w = rep(1, nrow(X)), intercept = TRUE) {
  o <- cbind(if (intercept) 1, X[, -j, drop = FALSE])
  m <- if (intercept) stats::weighted.mean(X[, j], w) else 0
  e <- stats::lm.wfit(o, X[, j], w)$residuals
  sum(w * (X[, j] - m)^2) / sum(w * e^2)
}

.vc_car <- function(fit) unname(car::vif(fit)[, 3L]^2)

.vc_performance <- function(fit) {
  capture.output(
    v <- performance::check_collinearity(fit, component = "conditional")
  )
  as.data.frame(v)$SE_factor^2
}

.vc_x <- function(d) {
  stats::model.matrix(~ x + z + g, d)[, -1L]
}

test_that("every class of the registry has a VIF tested or a reason tested", {
  skip_on_cran()
  reg <- table_regression_models()
  expect_type(reg$vif, "logical")
  expect_setequal(reg$class[reg$vif], c(.vc_open, .vc_open_first))
  expect_setequal(reg$class[!reg$vif], names(.vc_refused))
})

test_that("a refusal gives the reason of the class", {
  skip_on_cran()
  for (cl in names(.vc_refused)) {
    fit <- structure(list(), class = cl)
    err <- expect_error(
      .check_vif_token(list(fit), "vif"),
      paste0("`", cl, "`: "),
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
    text <- paste(conditionMessage(err), collapse = " ")
    expect_match(text, .vc_refused[[cl]], fixed = TRUE)
    expect_match(text, "table_regression_models()", fixed = TRUE)
  }
  # A subclass has the reason of its class, under its own name.
  expect_error(
    .check_vif_token(list(structure(list(), class = c("bam", "gam"))), "vif"),
    "`bam`: the collinearity of smooth terms",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # Through the function, on real fits.
  d <- .vc_data()
  expect_error(
    table_regression(
      nls(y ~ a + b * x, d, start = list(a = 0, b = 0)),
      show_columns = c("b", "vif")
    ),
    "not the coefficients of predictors",
    class = "spicy_invalid_input"
  )
  skip_if_not_installed("mgcv")
  skip_if_not_installed("nnet")
  expect_error(
    table_regression(mgcv::gam(y ~ s(x) + z, data = d), show_columns = "vif"),
    "mgcv::concurvity()",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_true("concurvity" %in% getNamespaceExports("mgcv"))
  expect_error(
    table_regression(
      nnet::multinom(ord ~ x + z, d, trace = FALSE),
      show_columns = "vif"
    ),
    "one set of coefficients per category",
    class = "spicy_invalid_input"
  )
  # Beside a model that has it, two classes give their two reasons.
  w <- expect_warning(
    .check_vif_token(
      list(
        lm(y ~ x + z, d),
        structure(list(), class = "gam"),
        structure(list(), class = "svyglm")
      ),
      "vif"
    ),
    class = "spicy_undefined_stat"
  )
  text <- paste(conditionMessage(w), collapse = " ")
  expect_match(text, "`gam`: ", fixed = TRUE)
  expect_match(text, "`svyglm`: ", fixed = TRUE)
})

test_that("brglmFit and gls: the VIF of car and of performance", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("performance")
  skip_if_not_installed("broom")
  skip_if_not_installed("brglm2")
  skip_if_not_installed("nlme")
  d <- .vc_data()
  br <- glm(bin ~ x + z + g, binomial, d, method = brglm2::brglmFit)
  expect_equal(.vc_at(br), .vc_car(br), tolerance = 1e-8)
  # performance reads the data of a gls fit by name, in the workspace first:
  # a name no object of a session has.
  vif_gls_data <- d
  gls <- nlme::gls(
    y ~ x + z + g,
    vif_gls_data,
    correlation = nlme::corCompSymm(form = ~ 1 | id)
  )
  expect_equal(.vc_at(gls), .vc_performance(gls), tolerance = 1e-8)
})

test_that("logistf, flic and flac: the variance of the Firth fit", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("logistf")
  d <- .vc_data()
  fl <- logistf::logistf(bin ~ x + z + g, d)
  firth <- .vc_hand(fl$var[-1L, -1L])
  expect_equal(.vc_at(fl), firth, tolerance = 1e-8)
  # The slopes of a FLIC fit are those of the Firth fit, variance included.
  # The table refits it: an optimizer in between.
  expect_equal(
    .vc_at(logistf::flic(fl)),
    firth,
    tolerance = 1e-6
  )
  # flac() looks its data up in the global environment: given by value.
  flac <- do.call(logistf::flac, list(bin ~ x + z + g, data = d))
  expect_equal(
    .vc_at(flac),
    .vc_hand(flac$var[-1L, -1L]),
    tolerance = 1e-8
  )
})

test_that("betareg, zeroinfl, hurdle, clmm and tobit: the VIF of performance", {
  skip_on_cran()
  skip_if_not_installed("performance")
  skip_if_not_installed("broom")
  skip_if_not_installed("betareg")
  skip_if_not_installed("pscl")
  skip_if_not_installed("ordinal")
  skip_if_not_installed("AER")
  d <- .vc_data()
  # The covariates of the precision and of the zero part stay out.
  fits <- list(
    betareg::betareg(prop ~ x + z + g | x, d),
    pscl::zeroinfl(count ~ x + z + g | z, d),
    pscl::hurdle(count ~ x + z + g | z, d, dist = "negbin"),
    ordinal::clmm(ord ~ x + z + g + (1 | id), data = d),
    AER::tobit(pos ~ x + z + g, data = d)
  )
  for (fit in fits) {
    # performance reads the Hessian that pscl differentiates numerically, the
    # table its own (.pscl_vcov()): they differ by 3e-8 here.
    numerical <- inherits(fit, c("zeroinfl", "hurdle"))
    expect_equal(
      .vc_at(fit),
      .vc_performance(fit),
      tolerance = if (numerical) 1e-3 else 1e-8,
      info = class(fit)[1L]
    )
  }
})

test_that("mmrm and geeglm: the model-based variance, not the sandwich", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("mmrm")
  skip_if_not_installed("geepack")
  d <- .vc_data()
  m <- mmrm::mmrm(y ~ x + z + g + us(visit | subject), d)
  own <- .vc_car(m)
  expect_equal(.vc_at(m), own, tolerance = 1e-8)
  emp <- mmrm::mmrm(
    y ~ x + z + g + us(visit | subject),
    d,
    vcov = "Empirical"
  )
  expect_equal(.vc_at(emp), own, tolerance = 1e-8)
  expect_gt(max(abs(.vc_car(emp) - own)), 0.01)
  d <- d[order(d$id), ]
  gee <- geepack::geeglm(
    bin ~ x + z + g,
    binomial,
    d,
    id = id,
    corstr = "exchangeable"
  )
  expect_equal(
    .vc_at(gee),
    .vc_hand(gee$geese$vbeta.naiv[-1L, -1L]),
    tolerance = 1e-8
  )
})

test_that("rms: the VIF of rms::vif() on a term of one coefficient", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- .vc_data()
  d$s <- survival::Surv(d$time, d$event)
  fits <- list(
    rms::ols(y ~ x + z + g, d, x = TRUE, y = TRUE),
    rms::lrm(bin ~ x + z + g, d, x = TRUE, y = TRUE),
    rms::lrm(ord ~ x + z + g, d, x = TRUE, y = TRUE),
    rms::Glm(count ~ x + z + g, poisson, d, x = TRUE, y = TRUE),
    rms::cph(s ~ x + z + g, d, x = TRUE, y = TRUE)
  )
  for (fit in fits) {
    cl <- class(fit)[1L]
    got <- .vc_at(fit)
    expect_equal(
      got[1:2],
      unname(rms::vif(fit)[c("x", "z")]),
      tolerance = 1e-8,
      info = cl
    )
    nm <- c("x", "z", "g=b", "g=c", "g=d")
    expect_equal(
      got,
      .vc_hand(stats::vcov(fit)[nm, nm]),
      tolerance = 1e-8,
      info = cl
    )
    # robcov() replaces the variance and keeps the model's.
    expect_equal(
      .vc_at(rms::robcov(fit, d$id)),
      got,
      tolerance = 1e-8,
      info = cl
    )
  }
  boot <- withr::with_seed(1, rms::bootcov(fits[[2L]], B = 20))
  expect_match(.vif_of_fit(boot)$reason, "bootcov() did not", fixed = TRUE)
  # The terms of an interaction are found under the names of rms.
  int <- .vif_of_fit(rms::ols(y ~ x * z + g, d))
  expect_true(int$interaction)
  expect_identical(int$rows$term, c("gb", "gc", "gd"))
})

test_that("lm_robust, rlm, lmrob and rq: the VIF of least squares on the design", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("estimatr")
  skip_if_not_installed("MASS")
  skip_if_not_installed("robustbase")
  skip_if_not_installed("quantreg")
  d <- .vc_data()
  ref <- .vc_car(lm(y ~ x + z + g, d, weights = w))
  expect_equal(ref[1L], .vc_r2(.vc_x(d), 1L, d$w), tolerance = 1e-8)
  expect_equal(ref[2L], .vc_r2(.vc_x(d), 2L, d$w), tolerance = 1e-8)
  fits <- list(
    estimatr::lm_robust(y ~ x + z + g, d, weights = w),
    estimatr::lm_robust(y ~ x + z + g, d, weights = w, clusters = id),
    MASS::rlm(y ~ x + z + g, d, weights = w),
    robustbase::lmrob(y ~ x + z + g, d, weights = w),
    quantreg::rq(y ~ x + z + g, data = d, weights = w)
  )
  for (fit in fits) {
    expect_equal(.vc_at(fit), ref, tolerance = 1e-8, info = class(fit)[1L])
  }
  plain <- .vc_car(lm(y ~ x + z + g, d))
  expect_equal(
    .vc_at(MASS::rlm(y ~ x + z + g, d)),
    plain,
    tolerance = 1e-8
  )
  expect_gt(max(abs(plain - ref)), 0.01)
  expect_message(
    alias <- estimatr::lm_robust(y ~ x + z + I(2 * x), d),
    "collinear"
  )
  expect_match(.vif_of_fit(alias)$reason, "aliased")
  # A design that is singular although no coefficient is missing.
  X <- cbind(a = 1:4, b = 2 * (1:4))
  expect_true(all(is.na(.vif_ls_cov(X))))
})

test_that("glmrob: the working weights of the glm at the estimates", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("robustbase")
  d <- .vc_data()
  bin <- robustbase::glmrob(bin ~ x + z + g, binomial, d)
  p <- stats::fitted(bin)
  d$ww <- p * (1 - p)
  expect_equal(
    .vc_at(bin),
    .vc_car(lm(y ~ x + z + g, d, weights = ww)),
    tolerance = 1e-8
  )
  # The number of trials of a binomial, the offset of a Poisson.
  d$n <- d$count + rep(1:4, 60L)
  prop <- robustbase::glmrob(cbind(count, n - count) ~ x + z + g, binomial, d)
  p <- stats::fitted(prop)
  d$ww <- d$n * p * (1 - p)
  expect_equal(
    .vc_at(prop),
    .vc_car(lm(y ~ x + z + g, d, weights = ww)),
    tolerance = 1e-8
  )
  # The weights of a fit multiply its trials.
  both <- robustbase::glmrob(
    cbind(count, n - count) ~ x + z + g,
    binomial,
    d,
    weights = w
  )
  p <- stats::fitted(both)
  d$ww <- d$w * d$n * p * (1 - p)
  expect_equal(
    .vc_at(both),
    .vc_car(lm(y ~ x + z + g, d, weights = ww)),
    tolerance = 1e-8
  )
  expect_warning(
    pois <- robustbase::glmrob(
      count ~ x + z + g + offset(log(w)),
      poisson,
      d
    ),
    "offset"
  )
  d$ww <- stats::fitted(pois)
  expect_equal(
    .vc_at(pois),
    .vc_car(lm(y ~ x + z + g, d, weights = ww)),
    tolerance = 1e-8
  )
})

test_that("glmrob: a Bianco-Yohai fit, logistic, has its VIF", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("robustbase")
  d <- .vc_data()
  utils::capture.output(
    by <- robustbase::glmrob(bin ~ x + z + g, binomial, d, method = "BY"),
    # The weights in the space of the covariates need continuous ones.
    wby <- robustbase::glmrob(bin ~ x + z, binomial, d, method = "WBY")
  )
  ww <- function(fit) {
    X <- stats::model.matrix(stats::formula(fit), d)
    p <- stats::plogis(drop(X %*% stats::coef(fit)))
    p * (1 - p)
  }
  d$ww <- ww(by)
  expect_equal(
    .vc_at(by),
    .vc_car(lm(y ~ x + z + g, d, weights = ww)),
    tolerance = 1e-8
  )
  d$ww <- ww(wby)
  expect_equal(
    .vc_at(wby, c("x", "z")),
    unname(car::vif(lm(y ~ x + z, d, weights = ww))),
    tolerance = 1e-8
  )
})

test_that("ivreg and iv_robust: the VIF of the second stage", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("AER")
  skip_if_not_installed("estimatr")
  d <- .vc_data()
  iv <- AER::ivreg(y ~ x + z + g | iv + z + g, data = d, weights = w)
  # x is replaced by its regression on the instruments.
  X <- .vc_x(d)
  X[, 1L] <- stats::fitted(lm(x ~ iv + z + g, d, weights = w))
  hand <- .vc_hand(solve(crossprod(sqrt(d$w) * cbind(1, X)))[-1L, -1L])
  expect_equal(hand[1L], .vc_r2(X, 1L, d$w), tolerance = 1e-8)
  expect_equal(.vc_at(iv), hand, tolerance = 1e-8)
  expect_equal(.vc_at(iv), .vc_car(iv), tolerance = 1e-8)
  rob <- estimatr::iv_robust(y ~ x + z + g | iv + z + g, d, weights = w)
  expect_equal(.vc_at(rob), hand, tolerance = 1e-8)
})

test_that("fixest: the VIF of the regressors within the absorbed effects", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("fixest")
  skip_if_not_installed("performance")
  skip_if_not_installed("car")
  skip_if_not_installed("estimatr")
  d <- .vc_data()
  within <- function(X, w = rep(1, nrow(X))) {
    apply(X, 2L, function(v) {
      v - ave(v * w, d$id, FUN = sum) / ave(w, d$id, FUN = sum)
    })
  }
  X <- within(.vc_x(d))
  one <- fixest::feols(y ~ x + z + g | id, d, vcov = "hetero", notes = FALSE)
  got <- .vc_at(one)
  expect_equal(
    got[1:2],
    c(.vc_r2(X, 1L, intercept = FALSE), .vc_r2(X, 2L, intercept = FALSE)),
    tolerance = 1e-8
  )
  expect_equal(got, .vc_hand(solve(crossprod(X))), tolerance = 1e-8)
  # The same model in estimatr, and its weighted two-way version.
  same <- estimatr::lm_robust(y ~ x + z + g, d, fixed_effects = ~id)
  expect_equal(.vc_at(same), got, tolerance = 1e-8)
  two <- fixest::feols(
    y ~ x + z + g | id + visit,
    d,
    weights = ~w,
    fixef.tol = 1e-10
  )
  D <- stats::model.matrix(~ x + z + g + id + visit, d)
  hand <- .vc_hand(solve(crossprod(sqrt(d$w) * D))[2:6, 2:6])
  expect_equal(.vc_at(two), hand, tolerance = 1e-6)
  two_rob <- estimatr::lm_robust(
    y ~ x + z + g,
    d,
    weights = w,
    fixed_effects = ~ id + visit
  )
  expect_equal(.vc_at(two_rob), hand, tolerance = 1e-8)
  for (fit in list(
    fixest::feglm(bin ~ x + z + g | id, d, family = binomial()),
    fixest::fepois(count ~ x + z + g | id, d),
    fixest::fenegbin(count ~ x + z + g | id, d)
  )) {
    nm <- c("x", "z", "gb", "gc", "gd")
    expect_equal(
      .vc_at(fit),
      .vc_hand(stats::vcov(fit, vcov = "iid")[nm, nm]),
      tolerance = 1e-8
    )
  }
  # Instrumental variables, with the effects absorbed.
  iv <- fixest::feols(y ~ z + g | id | x ~ iv, d)
  Z <- within(cbind(iv = d$iv, .vc_x(d)[, -1L]))
  X[, 1L] <- stats::lm.fit(Z, X[, 1L])$fitted.values
  hand <- .vc_hand(solve(crossprod(X)))
  expect_equal(.vc_at(iv), hand, tolerance = 1e-8)
  # `z` as an instrument too: the same model.
  same <- fixest::feols(y ~ z + g | id | x ~ iv + z, d, notes = FALSE)
  expect_equal(.vc_at(same), hand, tolerance = 1e-8)
  iv_rob <- estimatr::iv_robust(
    y ~ x + z + g | iv + z + g,
    d,
    fixed_effects = ~id
  )
  expect_equal(.vc_at(iv_rob), hand, tolerance = 1e-8)
})

test_that("fixest: the terms are read from the names of the coefficients", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("fixest")
  skip_if_not_installed("car")
  d <- .vc_data()
  # Without absorbed effects, that of lm; i() is a factor, whatever its
  # reference.
  ref <- .vc_car(lm(y ~ x + z + g, d))
  expect_equal(
    .vc_at(fixest::feols(y ~ x + z + i(g, ref = "b"), d), c("x", "z", "gc")),
    ref,
    tolerance = 1e-8
  )
  pow <- .vif_of_fit(fixest::feols(y ~ x + I(x^2) + z, d))$rows
  expect_identical(pow$term, c("x", "I(x^2)", "z"))
  expect_equal(
    pow$estimate,
    unname(car::vif(lm(y ~ x + I(x^2) + z, d))),
    tolerance = 1e-8
  )
  int <- .vif_of_fit(fixest::feols(y ~ x * g + z | id, d))
  expect_true(int$interaction)
  expect_identical(int$rows$term, "z")
  reason <- function(fit) .vif_of_fit(fit)$reason
  expect_match(reason(fixest::feols(y ~ i(g, x) + z | id, d)), "assigned")
  expect_match(reason(fixest::feols(y ~ 0 + x + z, d)), "no intercept")
  expect_match(
    reason(fixest::feols(y ~ x + z + I(2 * x), d, notes = FALSE)),
    "aliased"
  )
  expect_match(
    reason(fixest::feols(y ~ x + z + I(2 * x) | id, d, notes = FALSE)),
    "aliased"
  )
  # A regressor the fixed effects absorb leaves the others their VIF.
  d$fixed <- as.numeric(d$id)
  absorbed <- fixest::feols(y ~ x + fixed + z | id, d, notes = FALSE)
  expect_equal(
    .vif_of_fit(absorbed)$rows$estimate,
    .vif_of_fit(fixest::feols(y ~ x + z | id, d))$rows$estimate,
    tolerance = 1e-8
  )
  # So does one that their varying slopes absorb, with or without the fixed
  # effect itself, under weights and beside another fixed effect.
  d$s <- as.numeric(d$visit) + d$iv
  d$scaled <- d$s * d$fixed
  slopes <- function(f, ...) fixest::feols(f, d, notes = FALSE, ...)
  pairs <- list(
    list(slopes(y ~ x + s + z | id[s]), slopes(y ~ x + z | id[s])),
    list(slopes(y ~ x + scaled + z | id[[s]]), slopes(y ~ x + z | id[[s]])),
    list(
      slopes(y ~ x + scaled + z | visit + id[s], weights = ~w),
      slopes(y ~ x + z | visit + id[s], weights = ~w)
    ),
    list(
      slopes(y ~ x + scaled + z | visit[iv] + id[s] + t),
      slopes(y ~ x + z | visit[iv] + id[s] + t)
    )
  )
  for (p in pairs) {
    expect_length(p[[1L]]$collin.var, 1L)
    v <- .vif_of_fit(p[[1L]])
    expect_null(v$reason)
    expect_equal(
      v$rows$estimate,
      .vif_of_fit(p[[2L]])$rows$estimate,
      tolerance = 1e-6
    )
  }
  # Collinear with another regressor, not with the slopes.
  expect_match(reason(slopes(y ~ x + z + I(2 * x) | id[s])), "aliased")
})

test_that("plm: the transformed regressors of each model", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("plm")
  skip_if_not_installed("car")
  d <- .vc_data()
  fit <- function(model, f = y ~ x + z + g) {
    plm::plm(f, d, index = c("id", "t"), model = model)
  }
  X <- apply(.vc_x(d), 2L, function(v) v - ave(v, d$id))
  got <- .vc_at(fit("within"))
  expect_equal(got[1L], .vc_r2(X, 1L, intercept = FALSE), tolerance = 1e-8)
  expect_equal(got, .vc_hand(solve(crossprod(X))), tolerance = 1e-8)
  expect_equal(
    .vc_at(fit("pooling")),
    .vc_car(lm(y ~ x + z + g, d)),
    tolerance = 1e-8
  )
  random <- fit("random")
  expect_equal(.vc_at(random), .vc_car(random), tolerance = 1e-8)
  fd <- fit("fd")
  dX <- .vc_x(d)[order(d$id, d$t), ]
  dX <- (dX[-1L, ] - dX[-240L, ])[-(30L * 1:7), ]
  expect_equal(.vc_at(fd)[1L], .vc_r2(dX, 1L), tolerance = 1e-8)
  expect_equal(.vc_at(fd), .vc_car(fd), tolerance = 1e-8)
  means <- aggregate(cbind(x, z) ~ id, d, mean)
  bt <- .vif_of_fit(fit("between", y ~ x + z))$rows
  expect_equal(
    bt$estimate,
    rep(1 / (1 - cor(means$x, means$z)^2), 2L),
    tolerance = 1e-8
  )
  # A regressor the transformation removes is absorbed; a combination of
  # the others is aliased.
  d$fixed <- as.numeric(d$id)
  expect_identical(
    .vif_of_fit(fit("within", y ~ x + fixed + z))$rows$term,
    c("x", "z")
  )
  expect_match(
    .vif_of_fit(fit("within", y ~ x + z + I(2 * x)))$reason,
    "aliased"
  )
  # The instruments are no term of the model.
  iv <- fit("within", y ~ x + z + g | iv + z + g)
  nm <- names(stats::coef(iv))
  expect_equal(
    .vc_at(iv),
    .vc_hand(stats::vcov(iv)[nm, nm]),
    tolerance = 1e-8
  )
})

test_that("flexsurvreg: the covariates of the location parameter", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  d <- .vc_data()
  d$s <- survival::Surv(d$time, d$event)
  nm <- c("x", "z", "gb", "gc", "gd")
  fit <- flexsurv::flexsurvreg(s ~ x + z + g, data = d, dist = "weibull")
  expect_equal(
    .vc_at(fit),
    .vc_hand(stats::vcov(fit)[nm, nm]),
    tolerance = 1e-8
  )
  # The same model by survreg(): two optimizers.
  same <- survival::survreg(s ~ x + z + g, d)
  expect_equal(
    .vc_at(fit),
    .vc_hand(stats::vcov(same)[nm, nm]),
    tolerance = 1e-3
  )
  anc <- flexsurv::flexsurvreg(
    s ~ x + z + g,
    anc = list(shape = ~x),
    data = d,
    dist = "weibull"
  )
  expect_equal(
    .vc_at(anc),
    .vc_hand(stats::vcov(anc)[nm, nm]),
    tolerance = 1e-8
  )
})

test_that("selection: the outcome equation of a maximum-likelihood fit", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("sampleSelection")
  d <- .vc_data()
  d$obs <- withr::with_seed(5, d$iv + stats::rnorm(240L) > -0.5)
  d$seen <- ifelse(d$obs, d$y, NA)
  ml <- sampleSelection::selection(obs ~ x + z + iv, seen ~ x + z + g, d)
  # Four coefficients of the selection, then the intercept.
  hand <- .vc_hand(stats::vcov(ml)[6:10, 6:10])
  tbl <- table_regression(ml, show_columns = c("b", "vif"))
  r <- .vc_rows(tbl)
  expect_identical(
    r$term,
    paste("outcome:", c("x", "z", "gb", "gc", "gd"))
  )
  expect_equal(r$estimate, hand[c(1L, 2L, 3L, 3L, 3L)], tolerance = 1e-8)
  expect_gt(hand[1L], 1.3)
  expect_match(
    grep("^ x ", capture.output(print(tbl)), value = TRUE),
    formatC(hand[1L], format = "f", digits = 2L),
    fixed = TRUE
  )
  # The columns of the selection equation are empty, and the note says so.
  note <- function(x) paste(capture.output(print(x)), collapse = " ")
  said <- "VIF of a selection model: computed for its outcome equation only."
  expect_match(note(tbl), said, fixed = TRUE)
  ols <- lm(y ~ x + z, d)
  expect_match(
    note(table_regression(list(ols, ml), show_columns = c("b", "vif"))),
    said,
    fixed = TRUE
  )
  expect_no_match(
    note(table_regression(ols, show_columns = c("b", "vif"))),
    "selection model",
    fixed = TRUE
  )
  two <- sampleSelection::selection(
    obs ~ x + z + iv,
    seen ~ x + z + g,
    d,
    method = "2step"
  )
  expect_match(.vif_of_fit(two)$reason, "two-step")
})
