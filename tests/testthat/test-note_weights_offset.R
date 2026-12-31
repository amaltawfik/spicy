# The note names the prior weights and the offset of a model, as the call
# wrote them: "Weights: w." and "Offset: log(t).", after the design
# sentence and before the standard errors.

wo_data <- function() {
  set.seed(2)
  n <- 120
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(letters[1:6], n, TRUE)),
    w = runif(n, 0.5, 2),
    t = runif(n, 1, 5),
    one = 1
  )
  d$cnt <- rpois(n, d$t * exp(0.2 + 0.3 * d$x))
  d$y <- d$x + as.numeric(d$g) / 3 + rnorm(n)
  d$time <- rexp(n, exp(0.2 * d$x))
  d$status <- rbinom(n, 1, 0.8)
  d
}

wo_note <- function(m, ...) {
  out <- utils::capture.output(print(suppressWarnings(suppressMessages(
    table_regression(m, ...)
  ))))
  paste(grep("^Note", out, value = TRUE), collapse = "\n")
}

test_that("a weighted Poisson glm with an offset term: both sentences", {
  d <- wo_data()
  fit <- glm(cnt ~ x + offset(log(t)), poisson, d, weights = w)
  expect_match(
    wo_note(fit),
    "Poisson regression. Weights: w. Offset: log(t). Std. errors:",
    fixed = TRUE
  )
})

test_that("the offset argument, and two offsets joined", {
  d <- wo_data()
  expect_match(
    wo_note(glm(cnt ~ x, poisson, d, offset = log(t))),
    "Poisson regression. Offset: log(t). Std. errors:",
    fixed = TRUE
  )
  expect_match(
    wo_note(glm(cnt ~ x + offset(log(t)), poisson, d, offset = log(w))),
    "Offset: log(t) + log(w).",
    fixed = TRUE
  )
})

test_that("weights = d$w reads w; equal weights give no sentence", {
  d <- wo_data()
  expect_match(
    wo_note(glm(cnt ~ x, poisson, d, weights = d$w)),
    "Weights: w.",
    fixed = TRUE
  )
  expect_match(
    wo_note(glm(cnt ~ x, poisson, d, weights = d[["w"]] / 2)),
    "Weights: w/2.",
    fixed = TRUE
  )
  expect_no_match(
    wo_note(glm(cnt ~ x, poisson, d, weights = one)),
    "Weights",
    fixed = TRUE
  )
})

test_that("the weighted lm keeps its WLS label", {
  d <- wo_data()
  expect_match(
    wo_note(lm(y ~ x, d, weights = w)),
    "Linear regression. Weights: w. Std. errors: classical (WLS).",
    fixed = TRUE
  )
})

test_that("weighted lmer and coxph", {
  skip_if_not_installed("lme4")
  skip_if_not_installed("survival")
  d <- wo_data()
  expect_match(
    wo_note(lme4::lmer(y ~ x + (1 | g), d, weights = w)),
    "Linear mixed-effects regression. Weights: w.",
    fixed = TRUE
  )
  expect_match(
    wo_note(survival::coxph(
      survival::Surv(time, status) ~ x,
      d,
      weights = w
    )),
    "Cox proportional hazards regression. Weights: w.",
    fixed = TRUE
  )
})

test_that("nlme's variance-function weights give no sentence", {
  skip_if_not_installed("nlme")
  d <- wo_data()
  fit <- nlme::gls(y ~ x, d, weights = nlme::varIdent(form = ~ 1 | g))
  expect_no_match(wo_note(fit), "Weights", fixed = TRUE)
})

test_that("a survey design: the offset is said, the weights are not", {
  skip_if_not_installed("survey")
  d <- wo_data()
  des <- survey::svydesign(id = ~1, weights = ~w, data = d)
  note <- wo_note(survey::svyglm(
    cnt ~ x + offset(log(t)),
    des,
    family = quasipoisson
  ))
  expect_match(
    note,
    "residual degrees of freedom. Offset: log(t).",
    fixed = TRUE
  )
  expect_no_match(note, "Weights", fixed = TRUE)
})

test_that("two models, one weighted: the sentence names its model", {
  d <- wo_data()
  note <- wo_note(list(
    glm(cnt ~ x, poisson, d),
    glm(cnt ~ x, poisson, d, weights = w)
  ))
  expect_match(note, "Model 2: weights: w.", fixed = TRUE)
  # Both weighted alike: one bare sentence.
  note2 <- wo_note(list(
    glm(cnt ~ x, poisson, d, weights = w),
    glm(cnt ~ x + g, poisson, d, weights = w)
  ))
  expect_match(
    note2,
    "regression models. Weights: w. Std. errors",
    fixed = TRUE
  )
})

test_that("the offset argument rms::Glm() left out is not in the note", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- wo_data()
  said <- "`Glm()` left its `offset` argument out of the fit."
  fits <- list(
    rms::Glm(cnt ~ x, stats::poisson(), d, offset = log(t)),
    rms::Glm(cnt ~ x + offset(log(w)), stats::poisson(), d, offset = log(t))
  )
  for (fit in fits) {
    wrn <- testthat::capture_warnings(tab <- table_regression(fit))
    expect_length(wrn, 1L)
    expect_match(wrn, said, fixed = TRUE)
    expect_no_match(attr(tab, "note"), "log(t)", fixed = TRUE)
  }
  # The offset of the formula is in the fit, and stays in the note.
  expect_match(attr(tab, "note"), "Offset: log(w).", fixed = TRUE)
  expect_equal(
    unname(stats::coef(fits[[2L]])),
    unname(stats::coef(stats::glm(cnt ~ x + offset(log(w)), poisson, d))),
    tolerance = 1e-6
  )
  skip_if_not_installed("marginaleffects")
  # The AME say it: once in all.
  wrn <- testthat::capture_warnings(
    table_regression(fits[[1L]], show_columns = c("b", "ame"))
  )
  expect_length(grep(said, wrn, fixed = TRUE), 1L)
  own <- rms::Glm(cnt ~ x + offset(log(t)), stats::poisson(), d)
  expect_no_warning(tab <- table_regression(own))
  expect_match(attr(tab, "note"), "Offset: log(t).", fixed = TRUE)
})

test_that("the count part's offset of a zero-inflated model", {
  skip_if_not_installed("pscl")
  d <- wo_data()
  fit <- pscl::zeroinfl(cnt ~ x + offset(log(t)) | 1, data = d)
  expect_match(wo_note(fit), "Offset: log(t).", fixed = TRUE)
})

test_that("the one-sided formulas of a fixest call lose their tilde", {
  skip_if_not_installed("fixest")
  d <- wo_data()
  expect_match(
    wo_note(fixest::fepois(cnt ~ x | g, d, offset = ~ log(t))),
    "Poisson regression (fixed effects). Offset: log(t). Std. errors:",
    fixed = TRUE
  )
  expect_match(
    wo_note(fixest::fepois(cnt ~ x | g, d, weights = ~w, offset = ~ log(t))),
    "Weights: w. Offset: log(t).",
    fixed = TRUE
  )
})

test_that("the note in French", {
  withr::local_options(spicy.language = "fr")
  d <- wo_data()
  fit <- glm(cnt ~ x + offset(log(t)), poisson, d, weights = w)
  expect_match(
    wo_note(fit),
    "Pondération\u00A0: w. Décalage (offset)\u00A0: log(t).",
    fixed = TRUE
  )
})

test_that("weights or an offset held as values: the sentence without a name", {
  d <- wo_data()
  fw <- do.call(
    "glm",
    list(cnt ~ x, family = poisson, data = d, weights = d$w)
  )
  note_w <- wo_note(fw)
  expect_match(
    note_w,
    "Poisson regression. Weighted fit. Std. errors",
    fixed = TRUE
  )
  fo <- do.call(
    "glm",
    list(cnt ~ x, family = poisson, data = d, offset = log(d$t))
  )
  expect_match(wo_note(fo), "Fit with an offset.", fixed = TRUE)
  # Weights all 1 held as values: no sentence. Equal weights of 2 change
  # the information of the glm: they are said.
  f1 <- do.call(
    "glm",
    list(cnt ~ x, family = poisson, data = d, weights = rep(1, nrow(d)))
  )
  expect_no_match(wo_note(f1), "Weight", fixed = TRUE)
  f2 <- do.call(
    "glm",
    list(cnt ~ x, family = poisson, data = d, weights = rep(2, nrow(d)))
  )
  expect_match(wo_note(f2), "Weighted fit.", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  expect_match(wo_note(fw), "Ajustement pondéré.", fixed = TRUE)
  expect_match(
    wo_note(fo),
    "Ajustement avec décalage (offset).",
    fixed = TRUE
  )
})

test_that("weights held as values, read from the call when the model frame has none", {
  # multinom()'s model frame keeps no "(weights)" column: the values the
  # call holds decide whether the fit is weighted.
  skip_if_not_installed("nnet")
  d <- wo_data()
  d$o3 <- cut(d$y, 3, labels = c("lo", "mid", "hi"))
  fit_w <- function(w) {
    do.call(
      nnet::multinom,
      list(o3 ~ x, data = d, weights = w, trace = FALSE)
    )
  }
  expect_match(
    wo_note(fit_w(d$w)),
    "Multinomial logistic regression. Weighted fit. Reference outcome",
    fixed = TRUE
  )
  expect_no_match(wo_note(fit_w(rep(1, nrow(d)))), "Weight", fixed = TRUE)
  expect_match(wo_note(fit_w(rep(2, nrow(d)))), "Weighted fit.", fixed = TRUE)
})

test_that("the weights of a brms formula are read from its response", {
  fake <- function(f) {
    structure(list(formula = list(formula = f)), class = "brmsfit")
  }
  expect_identical(.reg_weights_text(fake(y | weights(w) ~ x)), "w")
  expect_identical(
    .reg_weights_text(fake(y | se(s) + weights(1 / v) ~ x + (1 | g))),
    "1/v"
  )
  expect_identical(.reg_weights_text(fake(y ~ x)), NA_character_)
  expect_identical(.reg_weights_text(fake(y | se(s) ~ x)), NA_character_)
  # A formula that cannot be read: the sentence without a name.
  local_mocked_bindings(.brms_weights_expr = function(fit) stop("unreadable"))
  expect_identical(.reg_weights_text(fake(y ~ x)), "")
})

test_that("the offset of a brms formula is in the note", {
  read <- function(f) {
    fit <- structure(list(formula = list(formula = f)), class = "brmsfit")
    .reg_offset_text(fit)
  }
  expect_identical(
    read(y | weights(w) ~ x + offset(log(t)) + (1 | g)),
    "log(t)"
  )
  expect_identical(read(y ~ x), NA_character_)
})

test_that("an expression that is not one prints nothing", {
  expect_identical(.reg_call_expr_text(c(1, 2, 3)), NA_character_)
  expect_identical(.reg_call_expr_text(~w), "w")
  expect_identical(.reg_call_expr_text(quote(log(d$t))), "log(t)")
  expect_identical(.reg_call_expr_text(quote(x[, 1])), "x[, 1]")
  expect_identical(.reg_weights_text(NULL), NA_character_)
  expect_identical(.reg_offset_text(NULL), NA_character_)
  expect_null(build_weights_offset_footer_block_from_frames(list()))
})

test_that("the offset of the scale of a clm() has its own sentence", {
  skip_on_cran()
  skip_if_not_installed("ordinal")
  d <- wo_data()
  d$o3 <- cut(d$y, 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  own <- "Offset: w, in the log standard deviation of the latent response."
  fit <- ordinal::clm(o3 ~ x, scale = ~ t + offset(w), data = d)
  expect_match(wo_note(fit), paste("odds).", own, "Std."), fixed = TRUE)
  both <- ordinal::clm(o3 ~ x + offset(log(t)), scale = ~ offset(w), data = d)
  expect_match(wo_note(both), paste("Offset: log(t).", own), fixed = TRUE)
  loc <- ordinal::clm(o3 ~ x + offset(log(t)), data = d)
  expect_no_match(wo_note(loc), "deviation", fixed = TRUE)
  # Beside a model without it, the sentence names its model.
  expect_match(
    wo_note(list(loc, fit)),
    "Model 2: offset: w, in the log standard deviation",
    fixed = TRUE
  )
  # `labels` names the variable there too.
  withr::local_options(spicy.language = "fr")
  expect_match(
    wo_note(fit, labels = c(w = "Poids")),
    paste0(
      "D\u00e9calage (offset)\u00a0: Poids, dans le logarithme de ",
      "l'\u00e9cart-type de la r\u00e9ponse latente."
    ),
    fixed = TRUE
  )
})

test_that("weights all equal to a value other than 1 are said", {
  skip_on_cran()
  d <- wo_data()
  d$w2 <- 2
  d$w1 <- 1
  # A constant weight of 2 doubles the information of a glm.
  expect_match(
    wo_note(glm(cnt ~ x, poisson, d, weights = w2)),
    "Weights: w2.",
    fixed = TRUE
  )
  expect_no_match(
    wo_note(glm(cnt ~ x, poisson, d, weights = w1)),
    "Weights",
    fixed = TRUE
  )
  skip_if_not_installed("survival")
  lu <- survival::lung
  lu$w2 <- 2
  expect_match(
    wo_note(survival::coxph(
      survival::Surv(time, status) ~ age,
      lu,
      weights = w2
    )),
    "Weights: w2.",
    fixed = TRUE
  )
})

# A model with an offset in its second component: the note names the
# component, and the likelihood of the fit is the one written with the
# offset there. `u` is an offset of the count or the mean, `v` of the other.
wo_parts <- function() {
  set.seed(3)
  n <- 400
  d <- data.frame(
    x = rnorm(n),
    z = rnorm(n),
    u = runif(n, -0.5, 0.5),
    v = runif(n, -1, 1)
  )
  mu <- exp(0.6 + 0.4 * d$x + d$u)
  d$cnt <- rpois(n, mu) * rbinom(n, 1, stats::plogis(0.8 - 0.3 * d$z - d$v))
  d$nb <- rnbinom(n, size = exp(0.7 + d$v), mu = exp(0.6 + 0.4 * d$x))
  m <- stats::plogis(0.3 * d$x)
  phi <- 8 * exp(d$v)
  d$b <- rbeta(n, m * phi, (1 - m) * phi)
  d
}
wo_eta <- function(b, x, offset) drop(b[[1L]] + b[[2L]] * x + offset)
# `ll` without the offset `v` is far from the one of the fit.
wo_expect_loglik <- function(fit, ll) {
  own <- as.numeric(stats::logLik(fit))
  expect_equal(ll(1), own, tolerance = 1e-6)
  expect_gt(abs(ll(0) - own), 1)
}
wo_zi <- function(y, mu, p) {
  sum(log(ifelse(y == 0, p, 0) + (1 - p) * stats::dpois(y, mu)))
}

test_that("the offset of a zero part is in the note", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- wo_parts()
  fit <- pscl::zeroinfl(cnt ~ x + offset(u) | z + offset(v), data = d)
  mu <- exp(wo_eta(coef(fit, "count"), d$x, d$u))
  g <- coef(fit, "zero")
  wo_expect_loglik(fit, function(k) {
    wo_zi(d$cnt, mu, stats::plogis(wo_eta(g, d$z, k * d$v)))
  })
  both <- "Offset: u. Offset: v, in the Zero-inflation component. Std."
  expect_match(wo_note(fit), both, fixed = TRUE)
  # One formula for the two parts: its offset enters both.
  one <- pscl::zeroinfl(cnt ~ x + offset(v), data = d)
  g <- coef(one, "zero")
  mu <- exp(wo_eta(coef(one, "count"), d$x, d$v))
  wo_expect_loglik(one, function(k) {
    wo_zi(d$cnt, mu, stats::plogis(wo_eta(g, d$x, k * d$v)))
  })
  expect_match(
    wo_note(one),
    "Offset: v. Offset: v, in the Zero-inflation component.",
    fixed = TRUE
  )
  # The `offset` argument is that of the count part alone.
  arg <- pscl::zeroinfl(cnt ~ x | z, data = d, offset = v)
  expect_match(wo_note(arg), "Offset: v. Std.", fixed = TRUE)

  hur <- pscl::hurdle(cnt ~ x | z + offset(v), data = d)
  mu <- exp(wo_eta(coef(hur, "count"), d$x, 0))
  g <- coef(hur, "zero")
  up <- d$cnt > 0
  wo_expect_loglik(hur, function(k) {
    p <- stats::plogis(wo_eta(g, d$z, k * d$v))
    pos <- stats::dpois(d$cnt, mu, log = TRUE) - log1p(-exp(-mu))
    sum(ifelse(up, log(p) + pos, log1p(-p)))
  })
  expect_match(
    gsub("\u00a0", " ", wo_note(hur)),
    "Offset: v, in the Zero hurdle, Pr(y > 0) component.",
    fixed = TRUE
  )
  # `labels` names the variable there too, and the French note its component.
  withr::local_options(spicy.language = "fr")
  expect_match(
    gsub("\u00a0", " ", wo_note(fit, labels = c(v = "Effort"))),
    paste0(
      "D\u00e9calage (offset) : u. D\u00e9calage (offset) : Effort, dans la ",
      "composante \u00ab ",
      spicy_str("label_block_zero_inflation"),
      " \u00bb."
    ),
    fixed = TRUE
  )
})

test_that("a part with an offset alone has its block, and no single value", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("pscl")
  skip_if_not_installed("betareg")
  d <- wo_parts()
  # The intercept of the block, its SE, and the sentence of the offset, which
  # names the block by its header.
  expect_block <- function(fit, block, b, se, header = block) {
    tab <- table_regression(fit)
    got <- broom::tidy(tab)
    got <- got[startsWith(got$term, block), ]
    expect_identical(got$term, paste0(block, "::(Intercept)"))
    expect_equal(got$estimate, b, tolerance = 1e-6, label = block)
    expect_equal(got$std.error, se, tolerance = 1e-6, label = block)
    rows <- table_regression(fit, output = "data.frame")$variable
    expect_true("nobs" %in% rows)
    expect_false(any(c("theta", "phi") %in% rows), label = block)
    expect_match(
      gsub("\u00a0", " ", wo_note(fit)),
      paste0("regression. Offset: v, in the ", header, " component. Std."),
      fixed = TRUE
    )
  }
  size <- glmmTMB::glmmTMB(
    nb ~ x,
    d,
    family = glmmTMB::nbinom2(),
    dispformula = ~ offset(v)
  )
  b <- glmmTMB::fixef(size)
  se <- sqrt(diag(stats::vcov(size, full = TRUE)))
  expect_block(size, "Dispersion", b$disp[[1L]], se[[3L]])
  expect_error(
    table_regression(size, show_fit_stats = c("nobs", "theta")),
    "a model has covariates or an offset in its `dispformula`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # That intercept is the log of theta for an offset of 0.
  mu <- exp(wo_eta(b$cond, d$x, 0))
  wo_expect_loglik(size, function(k) {
    theta <- exp(b$disp[[1L]] + k * d$v)
    sum(stats::dnbinom(d$nb, size = theta, mu = mu, log = TRUE))
  })

  beta <- glmmTMB::glmmTMB(
    b ~ x,
    d,
    family = glmmTMB::beta_family(),
    dispformula = ~ offset(v)
  )
  expect_block(
    beta,
    "Precision",
    glmmTMB::fixef(beta)$disp[[1L]],
    sqrt(diag(stats::vcov(beta, full = TRUE)))[[3L]]
  )
  same <- betareg::betareg(b ~ x | offset(v), data = d)
  prec <- summary(same)$coefficients$precision
  expect_block(same, "Precision", prec[[1L, 1L]], prec[[1L, 2L]])
  expect_equal(
    prec[[1L, 1L]],
    glmmTMB::fixef(beta)$disp[[1L]],
    tolerance = 1e-4
  )
  for (fit in list(beta, same)) {
    expect_error(
      table_regression(fit, show_fit_stats = c("nobs", "phi")),
      "needs a constant precision",
      class = "spicy_invalid_input"
    )
  }

  zero <- list(
    glmmTMB::glmmTMB(
      cnt ~ x,
      d,
      family = stats::poisson(),
      ziformula = ~ offset(v)
    ),
    pscl::zeroinfl(cnt ~ x | offset(v), data = d),
    pscl::hurdle(cnt ~ x | offset(v), data = d)
  )
  block <- c("Zero-inflation", "Zero-inflation", "Zero hurdle")
  header <- c(block[1:2], "Zero hurdle, Pr(y > 0)")
  for (i in 1:3) {
    s <- summary(zero[[i]])$coefficients
    s <- if (i == 1L) s$zi else s$zero
    # summary() of a pscl fit inverts a numerical Hessian, the table does not.
    se <- if (i == 1L) {
      s[[1L, 2L]]
    } else {
      sqrt(diag(.fit_vcov(zero[[i]])))[["zero_(Intercept)"]]
    }
    expect_block(zero[[i]], block[i], s[[1L, 1L]], se, header[i])
    expect_equal(se, s[[1L, 2L]], tolerance = 1e-3)
  }
})

test_that("a dispersion given by an offset, without a coefficient", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- wo_parts()
  d$y <- d$x + rnorm(nrow(d), 0, exp(d$v))
  fit <- glmmTMB::glmmTMB(y ~ x, d, dispformula = ~ 0 + offset(v))
  mu <- wo_eta(glmmTMB::fixef(fit)$cond, d$x, 0)
  wo_expect_loglik(fit, function(k) {
    sum(stats::dnorm(d$y, mu, exp(k * d$v), log = TRUE))
  })
  tab <- table_regression(fit, output = "data.frame")
  expect_false(any(c("Dispersion", "sigma") %in% tab$variable))
  expect_match(
    wo_note(fit),
    "Offset: v, in the Dispersion component.",
    fixed = TRUE
  )
  # glmmTMB leaves out a zero part without a coefficient, offset included.
  none <- glmmTMB::glmmTMB(
    cnt ~ x,
    d,
    family = stats::poisson(),
    ziformula = ~ 0 + offset(v)
  )
  plain <- glmmTMB::glmmTMB(cnt ~ x, d, family = stats::poisson())
  expect_equal(stats::logLik(none), stats::logLik(plain))
  expect_no_match(wo_note(none), "Offset", fixed = TRUE)
  expect_warning(
    table_regression(none),
    "`glmmTMB()` left the offset of `ziformula` out of the fit.",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  # The way out the warning gives: the zeros follow the offset.
  held <- glmmTMB::glmmTMB(
    cnt ~ x,
    d,
    family = stats::poisson(),
    ziformula = ~ offset(v),
    map = list(betazi = factor(NA)),
    start = list(betazi = 0)
  )
  mu <- exp(wo_eta(glmmTMB::fixef(held)$cond, d$x, 0))
  wo_expect_loglik(held, function(k) {
    wo_zi(d$cnt, mu, stats::plogis(k * d$v))
  })
  expect_no_warning(table_regression(held), message = "left the offset")
  expect_match(
    wo_note(held),
    "Offset: v, in the Zero-inflation component.",
    fixed = TRUE
  )
  # So does a part with a random effect and no coefficient.
  d$g <- gl(40, 10)
  re <- glmmTMB::glmmTMB(
    cnt ~ x,
    d,
    family = stats::poisson(),
    ziformula = ~ 0 + offset(v) + (1 | g)
  )
  expect_match(
    wo_note(re),
    "Offset: v, in the Zero-inflation component.",
    fixed = TRUE
  )
  # And the dispersion of a family that has none.
  for (dispformula in list(~ offset(v), ~ 0 + offset(v), ~x, ~ (1 | g))) {
    none <- glmmTMB::glmmTMB(
      cnt ~ x,
      d,
      family = stats::poisson(),
      dispformula = dispformula
    )
    expect_equal(stats::logLik(none), stats::logLik(plain))
    expect_no_match(wo_note(none), "Offset", fixed = TRUE)
    expect_warning(
      table_regression(none),
      "`glmmTMB()` left `dispformula` out of the fit.",
      fixed = TRUE,
      class = "spicy_caveat"
    )
  }
})

test_that("the offsets of the other parts of a glmmTMB fit are in the note", {
  skip_on_cran()
  skip_if_not_installed("glmmTMB")
  d <- wo_parts()
  zip <- glmmTMB::glmmTMB(
    cnt ~ x + offset(u),
    d,
    family = stats::poisson(),
    ziformula = ~ z + offset(v)
  )
  b <- glmmTMB::fixef(zip)
  mu <- exp(wo_eta(b$cond, d$x, d$u))
  wo_expect_loglik(zip, function(k) {
    wo_zi(d$cnt, mu, stats::plogis(wo_eta(b$zi, d$z, k * d$v)))
  })
  expect_match(
    wo_note(zip),
    "Offset: u. Offset: v, in the Zero-inflation component. Std.",
    fixed = TRUE
  )
  hur <- glmmTMB::glmmTMB(
    cnt ~ x,
    d,
    family = glmmTMB::truncated_poisson(),
    ziformula = ~ z + offset(v)
  )
  expect_match(
    gsub("\u00a0", " ", wo_note(hur)),
    "Offset: v, in the Zero hurdle, Pr(y = 0) component.",
    fixed = TRUE
  )
  size <- glmmTMB::glmmTMB(
    nb ~ x,
    d,
    family = glmmTMB::nbinom2(),
    dispformula = ~ z + offset(v)
  )
  b <- glmmTMB::fixef(size)
  mu <- exp(wo_eta(b$cond, d$x, 0))
  wo_expect_loglik(size, function(k) {
    theta <- exp(wo_eta(b$disp, d$z, k * d$v))
    sum(stats::dnbinom(d$nb, size = theta, mu = mu, log = TRUE))
  })
  expect_match(
    wo_note(size),
    "Offset: v, in the Dispersion component.",
    fixed = TRUE
  )
})

test_that("the offset of the precision of a betareg fit is in the note", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  d <- wo_parts()
  fit <- betareg::betareg(b ~ x | z + offset(v), data = d)
  m <- stats::plogis(wo_eta(coef(fit, "mean"), d$x, 0))
  g <- coef(fit, "precision")
  wo_expect_loglik(fit, function(k) {
    phi <- exp(wo_eta(g, d$z, k * d$v))
    sum(stats::dbeta(d$b, m * phi, (1 - m) * phi, log = TRUE))
  })
  expect_match(
    wo_note(fit),
    "Offset: v, in the Precision component.",
    fixed = TRUE
  )
  mean_only <- betareg::betareg(b ~ x | z, data = d, offset = u)
  expect_match(wo_note(mean_only), "Offset: u. Std.", fixed = TRUE)
})
