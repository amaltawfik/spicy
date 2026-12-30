# A predictor whose name, or whose levels, are not syntactic. The reference
# is the same model with plain names: same estimates, on the rows of the
# coefficients.

tn_data <- function(n = 160) {
  withr::local_seed(17)
  lv <- c("b c", "\u00e9t\u00e9 d'or", "z")
  d <- data.frame(
    age = stats::runif(n, 20, 80),
    k = factor(sample(lv, n, TRUE), levels = lv),
    w = rep(1:2, length.out = n),
    g = factor(rep(1:8, length.out = n))
  )
  eta <- 0.02 * (d$age - 50) + 0.6 * (d$k == "z") + 0.4 * d$w
  d$y <- eta + stats::rnorm(n) + seq(-1, 1, length.out = 8)[d$g]
  d$b <- stats::rbinom(n, 1, stats::plogis(eta - 0.6))
  d$c <- stats::rpois(n, exp(eta / 2)) * stats::rbinom(n, 1, 0.7)
  d$o <- cut(
    eta + stats::rlogis(n),
    c(-Inf, 0.2, 1.6, Inf),
    labels = c("lo", "mi", "hi")
  )
  d$time <- stats::rexp(n, exp(-eta))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d[["my age"]] <- d$age
  d[["my k"]] <- d$k
  d$w <- factor(d$w)
  d[["my w"]] <- d$w
  d
}

# The rows of the ticked fit against those of the plain one: the terms
# differ by the names alone.
tn_expect_same <- function(ticked, plain, type = "ame", rows = 4L, ...) {
  tidy <- function(fit) {
    withr::local_seed(5)
    x <- as.data.frame(broom::tidy(suppressMessages(table_regression(
      fit,
      show_columns = c("b", type),
      ...
    ))))
    x[order(x$estimate_type), ]
  }
  got <- tidy(ticked)
  want <- tidy(plain)
  bare <- function(x) gsub("`my (age|k|w)`", "\\1", x)
  expect_equal(bare(got$term), want$term)
  expect_true(any(grepl("`my ", got$term, fixed = TRUE)))
  expect_gte(sum(!is.na(want$estimate[want$estimate_type != "B"])), rows)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
  expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  expect_equal(bare(got$factor_term), want$factor_term)
  expect_equal(bare(got$factor_level), want$factor_level)
}

test_that("the AME of a lm or glm with a spaced name are on their rows", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- tn_data()
  ticked <- y ~ log(`my age`) + `my k` + factor(`my w`)
  plain <- y ~ log(age) + k + factor(w)
  tn_expect_same(stats::lm(ticked, d), stats::lm(plain, d))
  tn_expect_same(
    stats::glm(stats::update(ticked, b ~ .), stats::binomial, d),
    stats::glm(stats::update(plain, b ~ .), stats::binomial, d)
  )
  tn_expect_same(
    stats::lm(y ~ `my age` * `my k`, d),
    stats::lm(y ~ age * k, d),
    rows = 3L
  )
  tn_expect_same(stats::lm(ticked, d), stats::lm(plain, d), ame_type = "unit")
  skip_if_not_installed("clubSandwich")
  tn_expect_same(
    stats::lm(ticked, d),
    stats::lm(plain, d),
    vcov = "CR2",
    cluster = ~g
  )
  tn_expect_same(
    stats::glm(stats::update(ticked, b ~ .), stats::binomial, d),
    stats::glm(stats::update(plain, b ~ .), stats::binomial, d),
    vcov = "CR2",
    cluster = ~g
  )
})

test_that("a name with a parenthesis is read as a name", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- tn_data()
  d[["age (y"]] <- d$age
  got <- broom::tidy(table_regression(
    stats::lm(y ~ log(`age (y`) + k, d),
    show_columns = c("b", "ame")
  ))
  want <- broom::tidy(table_regression(
    stats::lm(y ~ log(age) + k, d),
    show_columns = c("b", "ame")
  ))
  expect_true("log(`age (y`)" %in% got$term[got$estimate_type == "ame"])
  expect_equal(got$estimate, want$estimate, tolerance = 1e-6)
})

test_that("the AME of the other classes with a spaced name are on their rows", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("broom")
  d <- tn_data()
  Surv <- survival::Surv
  fits <- list(
    survival = function(f) {
      survival::survreg(stats::update(f, Surv(time, ev) ~ .), d)
    },
    MASS = function(f) MASS::polr(stats::update(f, o ~ .), d, Hess = TRUE),
    nnet = function(f) {
      f <- stats::update(f, o ~ .)
      nnet::multinom(f, d, trace = FALSE, Hess = TRUE)
    },
    ordinal = function(f) ordinal::clm(stats::update(f, o ~ .), data = d),
    lme4 = function(f) {
      lme4::lmer(stats::update(f, y ~ . + (1 | g)), d)
    },
    glmmTMB = function(f) {
      glmmTMB::glmmTMB(stats::update(f, y ~ . + (1 | g)), d)
    },
    VGAM = function(f) {
      VGAM::vglm(stats::update(f, c ~ .), VGAM::poissonff, data = d)
    },
    quantreg = function(f) {
      quantreg::rq(stats::update(f, y ~ .), 0.43, data = d)
    },
    estimatr = function(f) estimatr::lm_robust(stats::update(f, y ~ .), d),
    fixest = function(f) {
      fixest::feols(stats::update(f, y ~ .), d, notes = FALSE)
    },
    pscl = function(f) {
      pscl::zeroinfl(
        stats::as.formula(paste("c ~", deparse1(f[[2L]]), "| 1")),
        data = d
      )
    },
    survey = function(f) {
      survey::svyglm(
        stats::update(f, y ~ .),
        survey::svydesign(~1, weights = ~1, data = d)
      )
    }
  )
  for (pkg in names(fits)) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      next
    }
    tn_expect_same(
      fits[[pkg]](~ `my age` + `my k`),
      fits[[pkg]](~ age + k),
      rows = if (pkg %in% c("MASS", "nnet", "ordinal")) 9L else 3L
    )
  }
  if (requireNamespace("survey", quietly = TRUE)) {
    des <- survey::svydesign(~1, weights = ~1, data = d)
    tn_expect_same(
      survey::svyolr(o ~ `my age` + `my k`, des),
      survey::svyolr(o ~ age + k, des),
      rows = 9L
    )
  }
  # A factor() of such a name, a number in the data.
  coded <- d
  coded[["my w"]] <- as.integer(d$w)
  tn_expect_same(
    MASS::polr(o ~ `my age` + factor(`my w`), coded, Hess = TRUE),
    MASS::polr(o ~ age + factor(w), d, Hess = TRUE),
    rows = 6L
  )
})

test_that("the survival differences of a spaced name are on their rows", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("broom")
  d <- tn_data()
  Surv <- survival::Surv
  for (f in list(survival::coxph, survival::survreg)) {
    tn_expect_same(
      f(Surv(time, ev) ~ `my age` + `my k`, d),
      f(Surv(time, ev) ~ age + k, d),
      type = "rmst",
      rows = 3L,
      tau = 1,
      boot_n = 4
    )
  }
})
