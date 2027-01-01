# ---------------------------------------------------------------------------
# The AME of a fit whose offset is a vector outside its data, of a fit with
# an aliased coefficient, and of a formula that takes a variable out.
#
# The reference is the same model written the other way: the offset in the
# data and the formula, the formula without the aliased term.
# ---------------------------------------------------------------------------

ao_data <- function(n = 400L) {
  set.seed(4)
  d <- data.frame(
    x = rnorm(n),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    z = runif(n, 0, 3),
    lo = rnorm(n, 0, 0.8),
    id = factor(rep(seq_len(n / 10), 10))
  )
  d$x2 <- 2 * d$x + 1
  d$h <- d$g
  l <- 0.4 * d$x + 0.3 * (d$g == "b") + d$lo
  d$y <- l + rnorm(n)
  d$cnt <- rpois(n, exp(l))
  d$b <- rbinom(n, 1, plogis(l))
  d$be <- rbeta(n, 5 * plogis(l), 5 * plogis(-l))
  d$be <- pmin(pmax(d$be, 0.01), 0.99)
  d$zi <- d$cnt * rbinom(n, 1, 0.7)
  d$zero <- rep(0:1, c(40, n - 40))
  d$w <- runif(n, 0.5, 2)
  d
}
ao_d <- ao_data()
# The same with missing values of x.
ao_dn <- ao_d
ao_dn$x[c(3, 9, 50, 120, 200)] <- NA
ao_off <- ao_d$lo

ao_ame <- function(fit, ...) {
  lo <- as.data.frame(table_regression(
    fit,
    show_columns = c("b", "ame", "ame_se"),
    output = "long",
    ...
  ))
  lo <- lo[lo$estimate_type == "ame" & !(lo$is_reference %in% TRUE), ]
  data.frame(
    term = lo$term,
    est = lo$estimate,
    se = lo$std.error,
    df = lo$df,
    t = lo$statistic
  )
}
# insight reads the data of a gam and of a glmrob from the workspace, which
# a test does not write to: the notice of the model frame is let through.
ao_quiet <- function(expr) {
  withCallingHandlers(expr, spicy_warning = function(w) {
    if (grepl("computed on the model frame", conditionMessage(w))) {
      invokeRestart("muffleWarning")
    }
  })
}
# The widest gap of a row, relative to the largest estimate and to the SE of
# the row.
ao_same <- function(a, b, label, est = 1e-8, se = 1e-3) {
  expect_gt(nrow(b), 0L)
  expect_identical(a$term, b$term, label = label)
  expect_true(all(is.finite(b$se)), label = label)
  expect_lt(
    max(abs(a$est - b$est)) / max(abs(b$est)),
    est,
    label = paste(label, "estimate")
  )
  expect_lt(max(abs(a$se / b$se - 1)), se, label = paste(label, "SE"))
}
# No AME, and a warning that holds each text of `...`.
ao_empty <- function(fit, ...) {
  said <- character()
  a <- withCallingHandlers(ao_ame(fit), spicy_fallback = function(w) {
    said <<- c(said, conditionMessage(w))
    invokeRestart("muffleWarning")
  })
  expect_false(any(is.finite(a$est)))
  for (text in c(...)) {
    expect_match(paste(said, collapse = "\n"), text, fixed = TRUE)
  }
}
ao_skip <- function(...) {
  skip_on_cran()
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
  for (p in c(...)) {
    skip_if_not_installed(p)
  }
}

# ---- An offset outside the data --------------------------------------------

test_that("the AME of a glm take the offset of its own rows", {
  ao_skip()
  outside <- list(
    subset = glm(cnt ~ x + g, poisson, ao_d, offset = ao_off, subset = z > 1),
    missing = glm(cnt ~ x + g, quasipoisson, ao_dn, offset = ao_off),
    binomial = glm(b ~ x + g, binomial, ao_dn, offset = ao_off),
    weights = glm(cnt ~ x + g, poisson, ao_d, offset = ao_off, weights = zero),
    column = glm(cnt ~ x + g, poisson, ao_d, offset = ao_d$lo, subset = z > 1),
    no_frame = glm(
      cnt ~ x + g,
      poisson,
      ao_d,
      offset = ao_off,
      subset = z > 1,
      model = FALSE
    ),
    two = glm(
      cnt ~ x + g + offset(z / 5),
      poisson,
      ao_d,
      offset = ao_off,
      subset = z > 1
    ),
    constant = glm(
      cnt ~ x + g,
      poisson,
      ao_d,
      offset = rep(2, 400),
      subset = z > 1
    )
  )
  inside <- list(
    subset = glm(cnt ~ x + g + offset(lo), poisson, ao_d, subset = z > 1),
    missing = glm(cnt ~ x + g + offset(lo), quasipoisson, ao_dn),
    binomial = glm(b ~ x + g + offset(lo), binomial, ao_dn),
    weights = glm(cnt ~ x + g + offset(lo), poisson, ao_d, weights = zero),
    column = glm(cnt ~ x + g + offset(lo), poisson, ao_d, subset = z > 1),
    no_frame = glm(cnt ~ x + g + offset(lo), poisson, ao_d, subset = z > 1),
    two = glm(
      cnt ~ x + g + offset(lo + z / 5),
      poisson,
      ao_d,
      subset = z > 1
    ),
    # A constant offset moves the intercept alone.
    constant = glm(cnt ~ x + g, poisson, ao_d, subset = z > 1)
  )
  for (k in names(outside)) {
    ao_same(ao_ame(outside[[k]]), ao_ame(inside[[k]]), k)
  }
  # The recycled offset gave another estimate, by more than 1 percent.
  p <- ao_ame(outside$subset)$est
  no <- glm(cnt ~ x + g, poisson, ao_d, subset = z > 1)
  expect_gt(max(abs(p - ao_ame(no)$est)), 0.01)
  # The other quantities, under a cluster-robust variance.
  if (requireNamespace("clubSandwich", quietly = TRUE)) {
    cl <- ao_d$id[ao_d$z > 1]
    for (type in c("unit", "sd")) {
      args <- list(ame_type = type, vcov = "CR2", cluster = cl)
      a <- do.call(ao_ame, c(list(outside$subset), args))
      b <- do.call(ao_ame, c(list(inside$subset), args))
      ao_same(a, b, type)
      expect_lt(max(abs(a$df / b$df - 1)), 1e-3)
    }
  }
})

test_that("the AME find an offset local to the function that fitted", {
  ao_skip()
  fitted_in <- function() {
    away <- ao_d$lo
    glm(cnt ~ x + g, poisson, ao_d, offset = away, subset = z > 1)
  }
  ao_same(
    ao_ame(fitted_in()),
    ao_ame(glm(cnt ~ x + g + offset(lo), poisson, ao_d, subset = z > 1)),
    "local"
  )
})

test_that("the other classes take the offset of their own rows", {
  ao_skip("betareg", "pscl", "robustbase", "brglm2", "survey", "geepack")
  pairs <- list(
    lm = list(
      lm(y ~ x + g, ao_dn, offset = ao_off),
      lm(y ~ x + g + offset(lo), ao_dn)
    ),
    betareg = list(
      betareg::betareg(be ~ x + g, ao_dn, offset = ao_off),
      betareg::betareg(be ~ x + g + offset(lo), ao_dn)
    ),
    zeroinfl = list(
      pscl::zeroinfl(zi ~ x + g | 1, ao_d, offset = ao_off, subset = z > 1),
      pscl::zeroinfl(zi ~ x + g + offset(lo) | 1, ao_d, subset = z > 1)
    ),
    hurdle = list(
      pscl::hurdle(zi ~ x + g | 1, ao_dn, offset = ao_off),
      pscl::hurdle(zi ~ x + g + offset(lo) | 1, ao_dn)
    ),
    brglm2 = list(
      glm(
        b ~ x + g,
        binomial,
        ao_dn,
        offset = ao_off,
        method = brglm2::brglmFit
      ),
      glm(
        b ~ x + g + offset(lo),
        binomial,
        ao_dn,
        method = brglm2::brglmFit
      )
    ),
    geeglm = list(
      geepack::geeglm(
        cnt ~ x + g,
        poisson,
        ao_d,
        id = id,
        offset = ao_off,
        subset = z > 1
      ),
      geepack::geeglm(
        cnt ~ x + g + offset(lo),
        poisson,
        ao_d,
        id = id,
        subset = z > 1
      )
    ),
    # robustbase says that it implements the offset in part.
    glmrob = suppressWarnings(list(
      robustbase::glmrob(cnt ~ x + g, poisson, ao_dn, offset = ao_off),
      robustbase::glmrob(cnt ~ x + g + offset(lo), poisson, ao_dn)
    )),
    svyglm = list(
      survey::svyglm(
        cnt ~ x + g,
        survey::svydesign(~1, weights = ~w, data = ao_dn),
        family = quasipoisson(),
        offset = ao_off
      ),
      survey::svyglm(
        cnt ~ x + g + offset(lo),
        survey::svydesign(~1, weights = ~w, data = ao_dn),
        family = quasipoisson()
      )
    )
  )
  for (k in names(pairs)) {
    a <- ao_quiet(ao_ame(pairs[[k]][[1]]))
    ao_same(a, ao_quiet(ao_ame(pairs[[k]][[2]])), k)
  }
})

test_that("an offset the predictions leave out empties the AME cells", {
  ao_skip("mgcv", "glmmTMB")
  # predict() of a gam never reads the `offset` argument. It is put in the
  # formula for the AME, but not beside an offset() term.
  ao_empty(
    mgcv::gam(cnt ~ x + g + offset(z), poisson, ao_d, offset = lo),
    "its offset, given as the `offset` argument, is left out"
  )
  # Under the identity link the slope does not depend on it.
  ao_same(
    ao_quiet(ao_ame(mgcv::gam(y ~ x + g, data = ao_d, offset = lo))),
    ao_quiet(ao_ame(mgcv::gam(y ~ x + g + offset(lo), data = ao_d))),
    "gam, identity"
  )
  # predict() of a glmmTMB fit fails on a vector given as the argument.
  why <- "its offset is not a column of its data"
  ao_empty(
    glmmTMB::glmmTMB(cnt ~ x + g + (1 | id), ao_dn, poisson, offset = ao_off),
    why,
    "refit with `+ offset(column)` in the formula"
  )
  ao_empty(glmmTMB::glmmTMB(cnt ~ x + g, ao_d, poisson, offset = ao_off), why)
})

test_that("a vector read by the offset of a glmmTMB formula keeps its AME", {
  ao_skip("glmmTMB")
  # Held in the data as any vector a formula keeps outside them: the AME are
  # those of the fit that has it as a column, `lo`, with missing rows and
  # with random effects too.
  ao_same(
    ao_ame(glmmTMB::glmmTMB(cnt ~ x + g + offset(ao_off), ao_d, poisson)),
    ao_ame(glmmTMB::glmmTMB(cnt ~ x + g + offset(lo), ao_d, poisson)),
    "glmmTMB, vector in the formula",
    est = 1e-6
  )
  on_missing <- function(f) glmmTMB::glmmTMB(f, ao_dn, poisson)
  ao_same(
    ao_ame(on_missing(cnt ~ x + g + offset(ao_off))),
    ao_ame(on_missing(cnt ~ x + g + offset(lo))),
    "glmmTMB, vector in the formula, missing rows",
    est = 1e-6
  )
  by_vector <- on_missing(cnt ~ x + g + offset(ao_off) + (1 | id))
  by_column <- on_missing(cnt ~ x + g + offset(lo) + (1 | id))
  for (re in c("marginal", "conditional")) {
    ao_same(
      ao_ame(by_vector, ame_re = re),
      ao_ame(by_column, ame_re = re),
      paste("glmmTMB, vector in the formula,", re),
      est = 1e-6
    )
  }
})

test_that("a vector as the offset of a fixest fit empties the AME cells", {
  ao_skip("fixest")
  ao_empty(
    fixest::fepois(cnt ~ x + g, ao_d, offset = ao_off),
    "its offset is not a column of its data",
    "refit with `offset = ~ column`"
  )
  # A number is an offset predict() reads.
  ao_same(
    ao_ame(fixest::fepois(cnt ~ x + g, ao_d, offset = 2)),
    ao_ame(fixest::fepois(cnt ~ x + g, ao_d)),
    "fepois, constant"
  )
})

test_that("a constant in the offset of a glmmTMB fit leaves its AME", {
  ao_skip("glmmTMB")
  k <- 2
  ao_same(
    ao_ame(glmmTMB::glmmTMB(cnt ~ x + g + offset(k * lo), ao_d, poisson)),
    ao_ame(glmmTMB::glmmTMB(cnt ~ x + g + offset(2 * lo), ao_d, poisson)),
    "glmmTMB, constant"
  )
  # With random effects, the marginal AME predict without them.
  mixed <- function(f) glmmTMB::glmmTMB(f, ao_d, poisson)
  by_name <- mixed(cnt ~ x + g + offset(k * lo) + (1 | id))
  by_value <- mixed(cnt ~ x + g + offset(2 * lo) + (1 | id))
  for (re in c("marginal", "zero", "conditional")) {
    ao_same(
      ao_ame(by_name, ame_re = re),
      ao_ame(by_value, ame_re = re),
      paste("glmmTMB, constant,", re)
    )
  }
  # A constant of the offset stays out of the predictors.
  centred <- ao_ame(mixed(cnt ~ I(x - k) + g + offset(k * lo) + (1 | id)))
  plain <- ao_ame(by_value)
  # The row of the coefficient, as for a constant written in the formula.
  expect_identical(centred$term, c("I(x - k)", "gb", "gc"))
  i <- match(plain$term, sub("I(x - k)", "x", centred$term, fixed = TRUE))
  centred$term <- sub("I(x - k)", "x", centred$term, fixed = TRUE)
  expect_identical(nrow(centred), nrow(plain))
  ao_same(centred[i, ], plain, "glmmTMB, constant in a term", est = 1e-4)
})

test_that("the offset rms::Glm() left out of the fit empties the AME cells", {
  ao_skip("rms")
  for (fit in list(
    rms::Glm(cnt ~ x + g, poisson, ao_d, offset = lo),
    rms::Glm(cnt ~ x + g, poisson, ao_d, offset = ao_off, subset = z > 1),
    rms::Glm(cnt ~ x + g, poisson, ao_dn, offset = ao_off)
  )) {
    ao_empty(
      fit,
      "AME of this `Glm` fit not computed: `Glm()` left its `offset` argument"
    )
  }
  ao_same(
    ao_ame(rms::Glm(cnt ~ x + g + offset(lo), poisson, ao_d)),
    ao_ame(glm(cnt ~ x + g + offset(lo), poisson, ao_d)),
    "Glm, formula"
  )
})

test_that("the AME of a multinom fit with an offset are refused unpredicted", {
  ao_skip("nnet")
  d <- ao_d
  d$m <- factor(rep_len(c("p", "q", "r", "q"), nrow(d)))
  d$o <- cbind(0, d$lo, -d$lo)
  fit <- nnet::multinom(m ~ x + g + offset(o), d, trace = FALSE)
  # predict() on data reads past the end of the design: it is not called.
  told <- 0L
  inner <- .ame_data_predict
  testthat::local_mocked_bindings(
    .ame_data_predict = function(model, newdata = NULL) {
      told <<- told + !is.null(newdata)
      inner(model, newdata)
    }
  )
  ao_empty(fit, "its predictions on data leave the offset out")
  expect_identical(told, 0L)
})

test_that("the AME of a gam take its `offset` argument", {
  ao_skip("mgcv")
  gam <- mgcv::gam
  fits <- list(
    column = list(
      gam(cnt ~ x + g, poisson, ao_d, offset = lo),
      gam(cnt ~ x + g + offset(lo), poisson, ao_d)
    ),
    subset = list(
      gam(cnt ~ x + g, poisson, ao_d, offset = ao_off, subset = z > 1),
      gam(cnt ~ x + g + offset(lo), poisson, ao_d, subset = z > 1)
    ),
    missing = list(
      gam(cnt ~ x + g, poisson, ao_dn, offset = ao_off),
      gam(cnt ~ x + g + offset(lo), poisson, ao_dn)
    ),
    # Weights, a column of the model frame before the offset.
    smooth = list(
      gam(
        cnt ~ s(z, by = g) + x + g,
        poisson,
        ao_d,
        weights = w,
        offset = lo
      ),
      gam(
        cnt ~ s(z, by = g) + x + g + offset(lo),
        poisson,
        ao_d,
        weights = w
      )
    ),
    bam = list(
      mgcv::bam(b ~ s(z) + x * g, binomial, ao_d, offset = lo),
      mgcv::bam(b ~ s(z) + x * g + offset(lo), binomial, ao_d)
    )
  )
  for (k in names(fits)) {
    ao_same(
      ao_quiet(ao_ame(fits[[k]][[1L]])),
      ao_quiet(ao_ame(fits[[k]][[2L]])),
      k
    )
  }
  # Without a smooth, a gam is a glm.
  ao_same(
    ao_quiet(ao_ame(fits$column[[1L]])),
    ao_ame(glm(cnt ~ x + g + offset(lo), poisson, ao_d)),
    "gam and glm"
  )
  # `discrete = TRUE` rounds the covariates in one prediction and not in the
  # other: 1.3e-4 on the SE.
  ao_same(
    ao_quiet(ao_ame(
      mgcv::bam(cnt ~ s(z) + x + g, poisson, ao_d, offset = lo, discrete = TRUE)
    )),
    ao_quiet(ao_ame(
      mgcv::bam(cnt ~ s(z) + x + g + offset(lo), poisson, ao_d, discrete = TRUE)
    )),
    "bam, discrete",
    se = 5e-3
  )
})

test_that("a gam that does not hold its offset is left as it is", {
  ao_skip("mgcv")
  fit <- mgcv::gam(cnt ~ x + g, poisson, ao_d, offset = lo)
  expect_s3_class(.ame_gam_offset(fit), "gam")
  fit$model[["(offset)"]] <- NULL
  expect_null(.ame_gam_offset(fit))
  expect_null(.ame_gam_offset(glm(cnt ~ x, poisson, ao_d, offset = lo)))
})

test_that("an error of predict() with a class of its own empties the AME cells", {
  ao_skip("glmmTMB")
  # R 4.7 signals a missing object with the class objectNotFoundError, which
  # is not a simpleError. The table stands on any error but spicy's own.
  fit <- glmmTMB::glmmTMB(cnt ~ x + g + (1 | id), ao_d, poisson)
  typed <- structure(
    class = c("objectNotFoundError", "error", "condition"),
    list(message = "object 'offset(ao_off)' not found", call = NULL)
  )
  testthat::local_mocked_bindings(.ame_re_parts = function(...) stop(typed))
  seen <- character()
  lo <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    )),
    spicy_warning = function(w) {
      seen <<- c(seen, class(w)[1L])
      invokeRestart("muffleWarning")
    }
  )
  expect_true("spicy_fallback" %in% seen)
  # The table stands, without the AME.
  expect_gt(sum(lo$estimate_type == "B"), 0L)
  expect_false(any(lo$estimate_type == "ame" & is.finite(lo$estimate)))
  # A refusal of spicy still stops the table.
  testthat::local_mocked_bindings(
    .ame_re_parts = function(...) {
      spicy_abort("Refused.", class = "spicy_unsupported")
    }
  )
  expect_error(ao_ame(fit), class = "spicy_unsupported")
})

# ---- An aliased coefficient ------------------------------------------------

test_that("an aliased coefficient leaves the SE of the other AME", {
  ao_skip("sandwich", "clubSandwich", "numDeriv")
  # The forward difference of marginaleffects leaves a noise of 7e-4 on the
  # SE of a glm here; Richardson's leaves less than 1e-6.
  withr::local_options(
    marginaleffects_numDeriv = list(method = "Richardson")
  )
  sound <- y ~ poly(z, 2) + x * g
  alias <- y ~ poly(z, 2) + x * g + x2
  fits <- list(
    lm = list(lm(alias, ao_d), lm(sound, ao_d)),
    glm = list(
      glm(update(alias, b ~ .), binomial, ao_d),
      glm(update(sound, b ~ .), binomial, ao_d)
    )
  )
  for (k in names(fits)) {
    expect_true(anyNA(coef(fits[[k]][[1]])))
    for (v in c("classical", "HC3", "CR2")) {
      args <- list(vcov = v, cluster = if (v == "CR2") ao_d$id)
      a <- do.call(ao_ame, c(list(fits[[k]][[1]]), args))
      b <- do.call(ao_ame, c(list(fits[[k]][[2]]), args))
      # No AME for the aliased predictor itself.
      expect_false(any(is.finite(unlist(a[a$term == "x2", c("est", "se")]))))
      a <- a[a$term != "x2", ]
      a <- a[match(b$term, a$term), ]
      ao_same(a, b, paste(k, v))
      expect_lt(max(abs(a$t / b$t - 1)), 1e-3)
      if (is.finite(b$df[1L])) {
        expect_lt(max(abs(a$df / b$df - 1)), 1e-3)
      }
    }
  }
})

# The rows of `a` for an aliased term are empty, the others those of `b`.
ao_twin <- function(a, b, label, gone = "x2") {
  hit <- a$term %in% gone
  expect_identical(sum(hit), length(gone), label = label)
  expect_true(all(is.na(a[hit, c("est", "se")])), label = label)
  a <- a[!hit, ]
  ao_same(a[match(b$term, a$term), ], b, label)
}

test_that("an aliased coefficient of a svyglm or lme4 fit has no AME", {
  ao_skip("survey", "lme4")
  des <- survey::svydesign(~id, weights = ~w, data = ao_d)
  ao_twin(
    ao_ame(survey::svyglm(y ~ x + x2 + g, des)),
    ao_ame(survey::svyglm(y ~ x + g, des)),
    "svyglm"
  )
  fit <- function(f) {
    suppressMessages(lme4::glmer(f, ao_d, poisson))
  }
  ao_twin(
    ao_ame(fit(cnt ~ x + x2 + g + (1 | id))),
    ao_ame(fit(cnt ~ x + g + (1 | id))),
    "glmer"
  )
  ao_twin(
    ao_ame(fit(cnt ~ x + g + h + (1 | id))),
    ao_ame(fit(cnt ~ x + g + (1 | id))),
    "glmer, factor",
    gone = c("hb", "hc")
  )
  # As for an lm, the warning says that another term carries the effect.
  w <- expect_warning(
    a <- ao_ame(survey::svyglm(y ~ I(x * 2) + x + g, des)),
    class = "spicy_undefined_stat"
  )
  expect_match(conditionMessage(w), "No AME for `x`", fixed = TRUE)
  expect_match(conditionMessage(w), "effect is in `I(x * 2)`.", fixed = TRUE)
  expect_false(any(is.finite(a$est[a$term == "x"])))
  # The text of the lm of the same formula.
  l <- expect_warning(
    ao_ame(lm(y ~ I(x * 2) + x + g, ao_d)),
    class = "spicy_undefined_stat"
  )
  expect_identical(conditionMessage(w), conditionMessage(l))
})

test_that("an aliased coefficient of a survreg fit leaves the other AME", {
  ao_skip("survival")
  d <- transform(ao_d, time = exp(y), status = zero)
  fit <- function(f) survival::survreg(f, d, dist = "lognormal")
  alias <- fit(survival::Surv(time, status) ~ x + x2 + g)
  sound <- fit(survival::Surv(time, status) ~ x + g)
  ao_twin(ao_ame(alias), ao_ame(sound), "survreg")
  ao_twin(
    ao_ame(alias, vcov = "CR1", cluster = ao_d$id),
    ao_ame(sound, vcov = "CR1", cluster = ao_d$id),
    "survreg, CR1"
  )
})

test_that("an aliased coefficient of a glmmTMB fit leaves the other AME", {
  ao_skip("glmmTMB")
  fit <- function(f, ...) {
    suppressMessages(glmmTMB::glmmTMB(f, ao_d, poisson, ...))
  }
  ame <- function(...) suppressMessages(ao_ame(...))
  ao_twin(
    ame(fit(cnt ~ x + x2 + g, ziformula = ~z)),
    ame(fit(cnt ~ x + g, ziformula = ~z)),
    "glmmTMB"
  )
  mixed <- list(fit(cnt ~ x + x2 + g + (1 | id)), fit(cnt ~ x + g + (1 | id)))
  for (re in c("marginal", "conditional")) {
    ao_twin(
      ame(mixed[[1L]], ame_re = re),
      ame(mixed[[2L]], ame_re = re),
      paste("glmmTMB", re)
    )
  }
  # glmmTMB::sandwich() stops on an aliased coefficient.
  for (vc in c("CR0", "CR1")) {
    ao_twin(
      ame(mixed[[1L]], vcov = vc),
      ame(mixed[[2L]], vcov = vc),
      paste("glmmTMB", vc)
    )
  }
  V <- .glmmTMB_sandwich(mixed[[1L]], ao_d$id)
  twin <- glmmTMB::sandwich(mixed[[2L]], full = TRUE, cluster = ao_d$id)
  gone <- which(is.na(diag(V)))
  expect_length(gone, 1L)
  expect_true(all(is.na(V[gone, ])))
  expect_equal(unname(V[-gone, -gone]), unname(twin), tolerance = 1e-3)
  # The search of a negative variance reads a matrix, not the list of
  # matrices vcov() gives here.
  frame <- list(coefs = data.frame(std_error = NaN), info = list(dv = "cnt"))
  expect_false(.warn_negative_variance(frame, mixed[[2L]], TRUE))
})

test_that("the sandwich of an aliased glmmTMB fit holds with a dispersion model", {
  ao_skip("glmmTMB")
  fit <- function(f) {
    suppressMessages(glmmTMB::glmmTMB(
      f,
      ao_d,
      glmmTMB::nbinom2,
      dispformula = ~g
    ))
  }
  alias <- fit(cnt ~ x + x2 + g + (1 | id))
  sound <- fit(cnt ~ x + g + (1 | id))
  ame <- function(m) suppressMessages(ao_ame(m, vcov = "CR0"))
  ao_twin(ame(alias), ame(sound), "glmmTMB, dispersion")
  # The Wald test of the change of a nested pair.
  change <- function(base, full) {
    m <- list(base, full)
    compute_nested_comparisons(
      m,
      frames = lapply(m, as_regression_frame, vcov = "CR0"),
      vcov_list = list("CR0", "CR0"),
      cluster_list = list(NULL, NULL)
    )$wald_chi2_change
  }
  a <- change(fit(cnt ~ x + x2 + (1 | id)), alias)
  b <- change(fit(cnt ~ x + (1 | id)), sound)
  expect_true(is.finite(b))
  expect_equal(a, b, tolerance = 1e-3)
})

test_that("the term tests of an aliased glmmTMB fit are those of its columns", {
  ao_skip("glmmTMB")
  tests <- function(f, ...) {
    fit <- suppressMessages(glmmTMB::glmmTMB(f, ao_d, poisson))
    rows <- as.data.frame(table_regression(
      fit,
      show_columns = c("b", "partial_chi2"),
      output = "long",
      ...
    ))
    rows <- rows[rows$estimate_type == "partial_chi2", ]
    expect_gt(nrow(rows), 0L)
    rows[c("term", "estimate", "df")]
  }
  # `h` is `g` again: a term without a column of its own.
  alias <- cnt ~ x + x2 + g + h + (1 | id)
  sound <- cnt ~ x + g + (1 | id)
  for (vc in c("classical", "CR0")) {
    expect_equal(
      tests(alias, vcov = vc),
      tests(sound, vcov = vc),
      tolerance = 1e-3,
      ignore_attr = "row.names"
    )
  }
})

test_that("the table of an aliased glmmTMB fit does not repeat its message", {
  ao_skip("glmmTMB")
  fit <- suppressMessages(glmmTMB::glmmTMB(
    cnt ~ x + x2 + g + (1 | id),
    ao_d,
    poisson
  ))
  for (vc in c("classical", "CR0")) {
    expect_no_message(table_regression(
      fit,
      vcov = vc,
      show_columns = c("b", "ame")
    ))
  }
  # That message alone.
  local_mocked_bindings(.glmmTMB_frame = function(fit, ...) {
    message("dropping columns from rank-deficient conditional model: x2")
    message("another")
  })
  expect_message(as_regression_frame.glmmTMB(fit), "another")
  said <- testthat::capture_messages(as_regression_frame.glmmTMB(fit))
  expect_length(said, 1L)
})

test_that("a polr or a svyolr shows the coefficient it drops, and the other AME", {
  ao_skip("MASS", "ordinal", "survey")
  d <- transform(
    ao_d,
    ord = cut(y, c(-Inf, -0.5, 1, Inf), c("lo", "mid", "hi")),
    ch = as.character(g),
    year = 1999 + (7 * seq_along(y)) %% 17
  )
  d$decade <- (d$year - 2007) / 10
  des <- survey::svydesign(~id, weights = ~w, data = d)
  polr <- function(f) MASS::polr(f, d, Hess = TRUE)
  svyolr <- function(f) survey::svyolr(f, des)
  # Both say at the fit that they drop a column.
  dropping <- function(fit, f) {
    expect_warning(out <- fit(f), "rank-deficient")
    out
  }
  # A term has a row for each of the three categories.
  same <- function(
    alias,
    sound,
    label,
    gone = "x2",
    ...,
    est = 1e-8,
    se = 1e-3
  ) {
    a <- ao_ame(alias, ...)
    b <- ao_ame(sound, ...)
    hit <- a$term %in% gone
    expect_identical(sum(hit), 3L * length(gone), label = label)
    expect_true(all(is.na(a[hit, c("est", "se")])), label = label)
    ao_same(a[!hit, ], b, label, est = est, se = se)
  }
  alias <- dropping(polr, ord ~ x + x2 + ch)
  same(alias, polr(ord ~ x + ch), "polr")
  design <- dropping(svyolr, ord ~ x + x2 + ch)
  same(design, svyolr(ord ~ x + ch), "svyolr")
  # The rows and the note of a clm.
  shown <- function(fit) {
    expect_match(
      attr(table_regression(fit), "note"),
      "Rank-deficient model: dropped coefficient(s) shown as",
      fixed = TRUE
    )
    rows <- as.data.frame(table_regression(fit, output = "long"))
    rows[c("term", "is_reference", "estimate", "std.error")]
  }
  clm <- shown(ordinal::clm(ord ~ x + x2 + ch, data = d))
  expect_true(is.na(clm$estimate[clm$term == "x2"]))
  expect_equal(shown(alias), clm, tolerance = 1e-3)
  expect_identical(shown(design)$term, clm$term)
  # The levels of a factor, an offset, a robust variance.
  same(
    dropping(polr, ord ~ x + g + h),
    polr(ord ~ x + g),
    "polr, factor",
    gone = c("hb", "hc")
  )
  same(
    dropping(polr, ord ~ x + x2 + g + offset(lo)),
    polr(ord ~ x + g + offset(lo)),
    "polr, offset"
  )
  same(
    dropping(polr, ord ~ x + x2 + g),
    polr(ord ~ x + g),
    "polr, CR1",
    vcov = "CR1",
    cluster = d$id
  )
  # A square. The two searches stop up to 1e-6 apart, by platform.
  alias <- dropping(polr, ord ~ x + x2 + decade + I(decade^2) + offset(lo))
  sound <- polr(ord ~ x + decade + I(decade^2) + offset(lo))
  for (v in c("classical", "CR1")) {
    cluster <- if (v == "CR1") d$id
    label <- paste("polr, decade,", v)
    same(alias, sound, label, est = 3e-5, vcov = v, cluster = cluster)
  }
  # Beside a year that is not centered and its square, the AME is differentiated
  # along the axes of the variance of the fit (.ame_axes()). The searches stop
  # short of the maximum, as the table says, and up to 2e-5 apart.
  alias <- dropping(polr, ord ~ x + x2 + year + I(year^2) + offset(lo))
  sound <- polr(ord ~ x + year + I(year^2) + offset(lo))
  withCallingHandlers(
    for (v in c("classical", "CR1")) {
      same(
        alias,
        sound,
        paste("polr, year,", v),
        est = 1e-3,
        se = 2e-2,
        vcov = v,
        cluster = if (v == "CR1") d$id
      )
    },
    spicy_nonconvergence = function(w) invokeRestart("muffleWarning")
  )
})

test_that("a dropped column leaves the AME of a glmrob, a mmrm and a plm", {
  ao_skip("robustbase", "mmrm", "plm")
  # `fem` is constant within each id.
  d <- transform(
    ao_d,
    visit = factor(rep(1:10, each = 40)),
    fem = as.integer(id) %% 2
  )
  twin <- function(fit, alias, sound, label, gone = "x2", ...) {
    a <- ao_quiet(ao_ame(fit(alias), ...))
    b <- ao_quiet(ao_ame(fit(sound), ...))
    ao_twin(a, b, label, gone)
    expect_equal(
      a$df[match(b$term, a$term)],
      b$df,
      tolerance = 1e-3,
      label = label
    )
  }
  twin(
    function(f) robustbase::glmrob(f, poisson, d),
    cnt ~ x + x2 + g,
    cnt ~ x + g,
    "glmrob"
  )
  twin(
    function(f) mmrm::mmrm(f, d),
    y ~ x + x2 + g + cs(visit | id),
    y ~ x + g + cs(visit | id),
    "mmrm"
  )
  plm <- function(f, model) {
    plm::plm(f, d, index = c("id", "visit"), model = model)
  }
  twin(
    function(f) plm(f, "pooling"),
    y ~ x + x2 + g,
    y ~ x + g,
    "plm, pooling"
  )
  random <- function(f) plm(f, "random")
  twin(random, y ~ x + x2 + g, y ~ x + g, "plm, random")
  twin(random, y ~ x + x2 + g, y ~ x + g, "plm, CR1", vcov = "CR1")
  expect_warning(
    twin(
      function(f) plm(f, "within"),
      y ~ x + fem + g,
      y ~ x + g,
      "plm, within",
      gone = "fem"
    ),
    "no variation within `id`",
    class = "spicy_caveat"
  )
})

# `ao_d` with a difference between its groups `id`: the variance of a random
# intercept is not 0.
ao_grouped <- function() {
  set.seed(5)
  u <- rnorm(40)[ao_d$id]
  transform(ao_d, y = y + u, cnt = rpois(400, exp(0.4 * x + u)))
}

# The table of `alias` has the coefficients `terms`, those of `sound` and a
# dash for each of `gone`, and its note says so.
ao_dropped <- function(alias, sound, terms, gone = "x2", ...) {
  shown <- function(fit) {
    rows <- as.data.frame(table_regression(fit, output = "long", ...))
    # The rows of the random part follow the coefficients.
    rows <- rows[rows$estimate_type == "B", ]
    list(
      note = attr(table_regression(fit, ...), "note"),
      rows = rows[c(
        "term",
        "factor_level",
        "is_reference",
        "estimate",
        "std.error",
        "p.value"
      )]
    )
  }
  a <- shown(alias)
  b <- shown(sound)
  expect_match(a$note, "Rank-deficient model", fixed = TRUE)
  expect_no_match(b$note, "Rank-deficient model", fixed = TRUE)
  expect_identical(a$rows$term, terms)
  hit <- terms %in% gone
  expect_identical(sum(hit), length(gone))
  expect_true(all(is.na(a$rows[hit, c("estimate", "std.error", "p.value")])))
  expect_equal(
    a$rows[!hit, ],
    b$rows,
    tolerance = 1e-3,
    ignore_attr = "row.names"
  )
}

test_that("a clmm shows the coefficient it drops", {
  ao_skip("ordinal")
  d <- transform(
    ao_grouped(),
    ord = cut(y, c(-Inf, -0.5, 1, Inf), c("lo", "mid", "hi"))
  )
  cuts <- c("lo|mid", "mid|hi")
  clmm <- function(f) suppressMessages(ordinal::clmm(f, data = d))
  ao_dropped(
    clmm(ord ~ x + x2 + g + (1 | id)),
    clmm(ord ~ x + g + (1 | id)),
    c("x", "x2", "ga", "gb", "gc", cuts)
  )
  # With the columns, clmm() drops the contrasts of its call, which name the
  # rows of `g` by their levels.
  by_sum <- list(g = "contr.sum")
  summed <- function(f) {
    suppressMessages(ordinal::clmm(f, data = d, contrasts = by_sum))
  }
  ao_dropped(
    summed(ord ~ g + x + x2 + (1 | id)),
    summed(ord ~ g + x + (1 | id)),
    c("g1", "g2", "x", "x2", cuts)
  )
})

test_that("a lme4 fit or a svyglm shows the coefficient it drops", {
  ao_skip("lme4", "lmerTest", "clubSandwich", "survey")
  terms <- c("(Intercept)", "x", "x2", "ga", "gb", "gc")
  d <- ao_grouped()
  mixed <- function(fit, y, ...) {
    alias <- stats::reformulate(c("x", "x2", "g", "(1 | id)"), y)
    sound <- stats::reformulate(c("x", "g", "(1 | id)"), y)
    ao_dropped(
      suppressMessages(fit(alias)),
      suppressMessages(fit(sound)),
      terms,
      ...
    )
  }
  mixed(function(f) lme4::lmer(f, d), "y")
  mixed(function(f) lme4::lmer(f, d), "y", vcov = "CR2", cluster = d$id)
  mixed(function(f) lmerTest::lmer(f, d), "y")
  mixed(function(f) lme4::glmer(f, d, poisson), "cnt")
  des <- survey::svydesign(~id, weights = ~w, data = ao_d)
  ao_dropped(
    survey::svyglm(y ~ x + x2 + g, des),
    survey::svyglm(y ~ x + g, des),
    terms
  )
  # The columns of a factor.
  ao_dropped(
    survey::svyglm(y ~ x + g + h, des),
    survey::svyglm(y ~ x + g, des),
    c("(Intercept)", "x", "ga", "gb", "gc", "ha", "hb", "hc"),
    gone = c("ha", "hb", "hc")
  )
})

test_that("the note says that a multinom or a gam keeps collinear predictors", {
  ao_skip("nnet", "mgcv")
  d <- transform(
    ao_d,
    cat = cut(y, c(-Inf, -0.5, 1, Inf), c("lo", "mid", "hi"))
  )
  said <- function(fit, ...) {
    grepl(
      "the estimates of collinear predictors are one solution among others.",
      attr(table_regression(fit, ...), "note"),
      fixed = TRUE
    )
  }
  multinom <- function(f) nnet::multinom(f, d, trace = FALSE, Hess = TRUE)
  expect_true(said(multinom(cat ~ x + x2 + g)))
  expect_false(said(multinom(cat ~ x + x2 + g), show_columns = "none"))
  expect_false(said(multinom(cat ~ x + g)))
  # The slope of `x` is in `s(x)` too.
  for (f in list(y ~ x + x2 + s(z), y ~ x + s(x))) {
    expect_true(said(mgcv::gam(f, data = d)))
  }
  expect_false(said(mgcv::gam(y ~ x + s(z), data = d)))
  expect_true(said(mgcv::bam(y ~ x + x2 + s(z), data = d)))
})

test_that("a polr with an empty level has the rows of the observed levels", {
  ao_skip("MASS")
  d <- transform(
    ao_d,
    ord = cut(y, c(-Inf, -0.5, 1, Inf), c("lo", "mid", "hi")),
    g = factor(g, c("a", "none", "b", "c"))
  )
  expect_warning(
    fit <- MASS::polr(ord ~ x + g, d, Hess = TRUE),
    "rank-deficient"
  )
  observed <- MASS::polr(ord ~ x + g, droplevels(d), Hess = TRUE)
  ao_same(ao_ame(fit), ao_ame(observed), "polr, empty level")
  tab <- table_regression(fit)
  expect_no_match(attr(tab, "note"), "Rank-deficient", fixed = TRUE)
  expect_identical(
    as.data.frame(table_regression(fit, output = "long"))$term,
    as.data.frame(table_regression(observed, output = "long"))$term
  )
  # Its data gone, a fit without its model frame has the coefficients it kept.
  fit <- local({
    gone <- d
    out <- suppressWarnings(MASS::polr(ord ~ x + x2, gone, model = FALSE))
    rm(gone)
    out
  })
  expect_equal(.cumulative_slopes(fit), fit$coefficients)
})

# ---- A variable taken out of the formula -----------------------------------

test_that("a variable of no term has no AME row", {
  ao_skip("clubSandwich")
  glm_terms <- function(f, ...) ao_ame(glm(f, poisson, ao_d), ...)$term
  for (f in list(
    cnt ~ x + z - z,
    cnt ~ x + g - g,
    cnt ~ x + I(z^2) - I(z^2),
    cnt ~ x + z:g - z:g,
    cnt ~ x + offset(z / 9),
    cnt ~ x + z + offset(z / 9) - z
  )) {
    expect_identical(ao_ame(lm(f, ao_d))$term, "x", label = deparse1(f))
    expect_identical(glm_terms(f), "x", label = deparse1(f))
  }
  expect_identical(
    glm_terms(cnt ~ x + z - z, vcov = "CR2", cluster = ao_d$id),
    "x"
  )
  # The variable stays when a term holds it.
  for (f in list(cnt ~ x * z - z, cnt ~ x + z + offset(z / 9))) {
    expect_setequal(ao_ame(lm(f, ao_d))$term, c("x", "z"))
    expect_setequal(glm_terms(f), c("x", "z"))
  }
  # Its AME is that of the same model without the term taken out.
  ao_same(
    ao_ame(glm(cnt ~ x + z - z, poisson, ao_d)),
    ao_ame(glm(cnt ~ x, poisson, ao_d)),
    "x + z - z"
  )
})

# ---- A formula with a `.` --------------------------------------------------

test_that("the AME of a fit with a `.` are those of the formula written out", {
  ao_skip("ordinal", "betareg", "geepack", "pscl")
  set.seed(4)
  d <- data.frame(
    x = rnorm(300),
    g = factor(rep(c("a", "b", "c"), 100)),
    w = rnorm(300),
    id = rep(1:60, 5)
  )
  d$ord <- cut(d$x + rlogis(300), c(-Inf, -1, 1, Inf), ordered_result = TRUE)
  d$share <- plogis(0.3 * d$x + rnorm(300))
  d$count <- rpois(300, exp(0.3 * d$x)) * rbinom(300, 1, 0.7)
  same <- function(fun, y) {
    # `w` and `id` are taken out: they have no effect and no AME.
    dot <- stats::reformulate(". - w - id", y)
    out <- stats::reformulate(c("x", "g"), y)
    data <- d[c(y, "x", "g", "w", "id")]
    a <- ao_ame(do.call(fun, list(dot, data = data)))
    b <- ao_ame(do.call(fun, list(out, data = data)))
    expect_setequal(b$term, c("x", "gb", "gc"))
    expect_identical(a$term, b$term)
    expect_equal(a$est, b$est, tolerance = 1e-6)
    expect_equal(a$se, b$se, tolerance = 1e-3)
  }
  same(ordinal::clm, "ord")
  same(betareg::betareg, "share")
  same(pscl::zeroinfl, "count")
  # The clusters of a GEE have no AME either.
  gee <- geepack::geeglm(count ~ . - w - id - ord - share, id = id, data = d)
  expect_setequal(ao_ame(gee)$term, c("x", "gb", "gc"))
})

test_that("a merMod fit with a `.` reads as the formula written out", {
  ao_skip("lme4")
  set.seed(5)
  d <- data.frame(
    x = rnorm(300),
    g = factor(rep(c("a", "b", "c"), 100)),
    id = rep(1:30, each = 10)
  )
  d$y <- d$x + rnorm(30)[d$id] + rnorm(300)
  dot <- lme4::lmer(y ~ . - id + (1 | id), data = d)
  out <- lme4::lmer(y ~ x + g + (1 | id), data = d)
  shown <- function(fit) table_regression(fit, labels = c(g = "Group"))
  expect_true(all(c("Group:", "a (ref.)") %in% trimws(shown(dot)$Variable)))
  expect_identical(shown(dot)$Variable, shown(out)$Variable)
  expect_identical(shown(dot)$B, shown(out)$B)
})

# ---- A `.` in the formula of an lme4 or plm fit ----------------------------

# The columns of the model alone: `.` stands for x, z, g and id.
ao_dot <- function() {
  d <- ao_d[c("x", "z", "g", "id")]
  set.seed(6)
  u <- rnorm(40)[d$id] + 0.8 * rnorm(40)[d$id] * d$z
  d$y <- d$x + 0.4 * (d$g == "b") + u + rnorm(nrow(d))
  d
}

# The model with a `.` (`dot`) and the same without (`out`): the two tables
# have the same rows and note, and behind them the same terms, estimates and
# standard errors.
ao_twins <- function(dot, out, ...) {
  shown <- lapply(list(dot, out), table_regression, ...)
  expect_identical(shown[[1L]]$Variable, shown[[2L]]$Variable)
  expect_identical(attr(shown[[1L]], "note"), attr(shown[[2L]], "note"))
  long <- lapply(shown, tidy.spicy_regression_table)
  a <- long[[1L]]
  b <- long[[2L]]
  same <- c("term", "estimate_type", "factor_term", "factor_level")
  expect_identical(a[same], b[same])
  if ("ame" %in% list(...)$show_columns) {
    expect_true("ame" %in% b$estimate_type)
  }
  # The widest gap, relative to the largest estimate of the same type and to
  # the standard error of the row.
  widest <- ave(abs(b$estimate), b$estimate_type, FUN = max)
  expect_lt(max(abs(a$estimate - b$estimate) / widest), 1e-6)
  expect_lt(max(abs(a$std.error / b$std.error - 1), na.rm = TRUE), 1e-3)
  shown[[1L]]
}

# Two writings of the same predictions under other coefficients: the same AME.
# `log(x)` names the row of its variable, or is the variable.
ao_same_ame <- function(dot, out, label = "AME") {
  a <- ao_ame(dot)
  b <- ao_ame(out)
  a$term <- sub("log(x)", "x", a$term, fixed = TRUE)
  b$term <- sub("log(x)", "x", b$term, fixed = TRUE)
  ao_same(a[order(a$term), ], b[order(b$term), ], label, est = 1e-6)
}

test_that("a lmer with a `.` has the AME, the betas and the test of its twin", {
  ao_skip("lme4")
  d <- ao_dot()
  dot <- lme4::lmer(y ~ . - id + (1 | id), data = d)
  out <- lme4::lmer(y ~ x + z + g + (1 | id), data = d)
  tab <- ao_twins(
    dot,
    out,
    show_columns = c("b", "se", "beta", "ame", "ame_se"),
    standardized = "refit"
  )
  # The test of the random part: a linear regression on the same predictors
  # is the reference, by hand.
  lr <- as.numeric(
    2 * (logLik(lme4::refitML(dot)) - logLik(lm(y ~ x + z + g, data = d)))
  )
  expect_gt(lr, 10)
  expect_no_match(attr(tab, "note"), "p = 1.000", fixed = TRUE)
  expect_setequal(ao_ame(dot)$term, c("x", "z", "gb", "gc"))
  # No intercept, no fixed effect left, a random slope.
  ao_twins(
    lme4::lmer(y ~ 0 + . - id + (1 | id), data = d),
    lme4::lmer(y ~ 0 + x + z + g + (1 | id), data = d),
    show_columns = c("b", "ame")
  )
  ao_twins(
    lme4::lmer(y ~ . - x - z - g - id + (1 | id), data = d),
    lme4::lmer(y ~ 1 + (1 | id), data = d)
  )
  ao_twins(
    lme4::lmer(y ~ . - id + (z || id), data = d),
    lme4::lmer(y ~ x + z + g + (z || id), data = d),
    show_columns = c("b", "ame"),
    show_re = FALSE
  )
})

# The table and what it says, by class of warning.
ao_said <- function(...) {
  out <- list(caveat = character(), fallback = character())
  out$tab <- withCallingHandlers(
    table_regression(...),
    spicy_caveat = function(w) {
      out$caveat <<- c(out$caveat, conditionMessage(w))
      invokeRestart("muffleWarning")
    },
    spicy_fallback = function(w) {
      out$fallback <<- c(out$fallback, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  out
}

test_that("an offset stays in a lme4 fit with a `.`", {
  ao_skip("lme4")
  d <- ao_dot()
  d$id <- as.integer(d$id)
  # lme4 takes the offset as a predictor too, which is taken out here.
  dot <- lme4::lmer(y ~ . - id - offset(z) + offset(z) + (1 | id), data = d)
  bare <- .fit_without_dot(dot)
  expect_false("." %in% all.names(formula(bare)))
  expect_true("offset" %in% all.names(formula(bare)))
  expect_equal(predict(bare, newdata = d), fitted(dot), tolerance = 1e-8)
})

test_that("what a `.` takes beside the data is said once per model", {
  ao_skip("lme4", "nlme")
  d <- ao_dot()
  d$y <- exp(d$y / 3)
  w <- ao_d$w
  o <- ao_d$lo
  f <- y ~ . - id + (1 | id)
  # lme4 does not converge on a response that is its own predictor.
  fits <- suppressMessages(suppressWarnings(list(
    "the response `log(y)` as a predictor" = lme4::lmer(
      log(y) ~ . - id + (1 | id),
      data = d
    ),
    "the weights `w` as a predictor" = lme4::lmer(f, data = d, weights = w),
    "the offset `o` as a predictor" = lme4::lmer(f, data = d, offset = o),
    "the offset `x^2` as a predictor" = lme4::lmer(
      y ~ . - id + offset(x^2) + (1 | id),
      data = d
    ),
    # The weights of this call are numbers, without a name.
    "the response `log(y)` and the weights as predictors" = do.call(
      lme4::lmer,
      list(log(y) ~ . - id + (1 | id), data = d, weights = w)
    )
  )))
  for (what in names(fits)) {
    for (columns in list(c("b", "se"), c("b", "ame"), c("b", "beta"))) {
      said <- ao_said(
        fits[[what]],
        show_columns = columns,
        standardized = if ("beta" %in% columns) "refit" else "none"
      )
      expect_length(said$caveat, 1L)
      expect_match(
        said$caveat,
        paste("In this `lmerMod` model, the `.` of the formula takes", what),
        fixed = TRUE
      )
      # The empty column has its own reason, and does not say it again.
      expect_length(said$fallback, sum(c("ame", "beta") %in% columns))
      for (reason in said$fallback) {
        expect_match(reason, "the data have no variables? `")
      }
    }
  }
  # lme() of nlme takes the response the same way.
  fit <- nlme::lme(
    log(y) ~ . - id,
    random = ~ 1 | id,
    data = d,
    control = nlme::lmeControl(opt = "optim", returnObject = TRUE)
  )
  said <- ao_said(fit, show_columns = c("b", "ame"))
  expect_match(
    said$caveat,
    "In this `lme` model, the `.` of the formula takes the response `log(y)`",
    fixed = TRUE,
    all = FALSE
  )
  expect_match(
    said$fallback,
    "the data have no variable `log(y)`",
    fixed = TRUE,
    all = FALSE
  )
  # Each model of the table is asked, in a table of fit statistics too.
  said <- ao_said(unname(fits[1:2]), show_columns = "none")
  expect_length(grep("the `.` of the formula", said$caveat, fixed = TRUE), 2L)
  # The `.` of the other engines leaves the variables of the response out.
  expect_no_warning(tab <- table_regression(lm(log(y) ~ . - id, d)))
  expect_false(any(grepl("y", trimws(tab$Variable)[2:7], fixed = TRUE)))
})

test_that("weights a `.` takes as a predictor leave no betas", {
  ao_skip("lme4")
  d <- ao_dot()
  w <- ao_d$w
  fit <- lme4::lmer(y ~ . - id + (1 | id), data = d, weights = w)
  expect_true("`(weights)`" %in% names(lme4::fixef(fit)))
  said <- ao_said(fit, show_columns = c("b", "beta"), standardized = "refit")
  expect_match(
    said$fallback,
    "stopped with: the data have no variable `(weights)`, a predictor",
    fixed = TRUE
  )
  expect_true(all(c("g:", "a (ref.)") %in% trimws(said$tab$Variable)))
  expect_no_match(attr(said$tab, "note"), "p = 1.000", fixed = TRUE)
})

test_that("a plm with a `.` has the rows and the AME of its twin", {
  ao_skip("plm")
  d <- ao_dot()
  d$time <- factor(rep(1:10, each = 40))
  # plm itself warns when it fits a `.`.
  fit <- function(f, ...) {
    suppressWarnings(
      plm::plm(f, data = d, index = c("id", "time"), ...)
    )
  }
  tab <- ao_twins(
    fit(y ~ . - id - time),
    fit(y ~ x + z + g),
    show_columns = c("b", "ame"),
    labels = c(g = "Group")
  )
  expect_true(all(c("Group:", "a (ref.)") %in% trimws(tab$Variable)))
  ao_twins(
    fit(y ~ . - id - time, model = "random"),
    fit(y ~ x + z + g, model = "random"),
    show_columns = c("b", "ame")
  )
  # A function of a variable beside the `.` is one term, not two.
  dots <- list(
    y ~ . - id - time - x + I(x^2),
    y ~ . - id - time - g + factor(g),
    y ~ . - id - time - x + poly(x, 2)
  )
  outs <- list(
    y ~ z + g + I(x^2),
    y ~ x + z + factor(g),
    y ~ z + g + poly(x, 2)
  )
  for (k in seq_along(dots)) {
    for (model in c("pooling", "within", "random")) {
      dot <- fit(dots[[k]], model = model)
      expect_true(any(startsWith(names(coef(dot)), "`")))
      ao_twins(
        dot,
        fit(outs[[k]], model = model),
        show_columns = c("b", "se", if (k < 3L) "ame"),
        vcov = if (model == "within") "CR1" else "classical"
      )
    }
  }
  # A formula in two parts has its `.` read by plm, and is left as it is.
  iv <- fit(y ~ x + z | . - z + g)
  expect_identical(.fit_without_dot(iv), iv)
})

test_that("no AME when a `.` takes the weights or the response, said once", {
  ao_skip("lme4", "plm")
  d <- ao_dot()
  w <- ao_d$w
  none <- function(fit, column, takes) {
    said <- ao_said(fit, show_columns = c("b", "ame"), output = "long")
    lo <- said$tab
    expect_false(any(is.finite(lo$estimate[lo$estimate_type == "ame"])))
    dot <- grep("the `.` of", said$caveat, fixed = TRUE, value = TRUE)
    expect_length(dot, 1L)
    expect_match(dot, takes, fixed = TRUE)
    expect_length(said$fallback, 1L)
    expect_match(
      said$fallback,
      sprintf(
        "not computed: the data have no variable `%s`, a predictor of the model.",
        column
      ),
      fixed = TRUE
    )
    expect_match(
      said$fallback,
      "Write the predictors in the formula",
      fixed = TRUE
    )
  }
  none(
    lme4::lmer(y ~ . - id + (1 | id), data = d, weights = w),
    "(weights)",
    "takes the weights `w` as a predictor"
  )
  p <- d
  p$time <- factor(rep(1:10, each = 40))
  p$w <- w
  at <- c("id", "time")
  # plm itself warns when it fits a `.`.
  weighted <- suppressWarnings(plm::plm(
    y ~ . - id - time - w,
    data = p,
    index = at,
    weights = w,
    model = "pooling"
  ))
  expect_true("`(weights)`" %in% names(coef(weighted)))
  none(weighted, "(weights)", "takes the weights `w` as a predictor")
  # plm leaves an offset out of the fit, and its `.` takes it.
  shifted <- suppressWarnings(
    plm::plm(y ~ . - id - time - w, p, index = at, offset = w)
  )
  none(shifted, "offset", "takes the offset `w` as a predictor")
  # Both read the `.` on their model frame, where `log(y)` is a column.
  d$y <- p$y <- exp(d$y / 3)
  mixed <- suppressWarnings(lme4::lmer(log(y) ~ . - id + (1 | id), data = d))
  expect_true("`log(y)`" %in% names(lme4::fixef(mixed)))
  none(mixed, "log(y)", "takes the response `log(y)` as a predictor")
  panel <- suppressWarnings(
    plm::plm(log(y) ~ . - id - time - w, p, index = at, model = "pooling")
  )
  expect_true("`log(y)`" %in% names(coef(panel)))
  none(panel, "log(y)", "takes the response `log(y)` as a predictor")
})

test_that("a function of a variable beside the `.` of a lme4 fit is one term", {
  ao_skip("lme4")
  d <- ao_dot()
  fit <- function(f) suppressMessages(lme4::lmer(f, data = d))
  same <- function(dot, out, term) {
    # lme4 has the term twice: the column of its model frame, named with
    # backticks, has the coefficients.
    named <- names(lme4::fixef(dot))
    expect_true(any(startsWith(named, paste0("`", term, "`"))))
    expect_no_warning(
      tab <- ao_twins(dot, out, show_columns = c("b", "se", "ame", "ame_se"))
    )
    # The fit of the user is left as it is.
    expect_identical(names(lme4::fixef(dot)), named)
    tab
  }
  tab <- same(
    fit(y ~ . - x - id + poly(x, 2) + (1 | id)),
    fit(y ~ z + g + poly(x, 2) + (1 | id)),
    "poly(x, 2)"
  )
  expect_match(inline(tab, x, column = "ame"), "[0-9]")
  same(
    fit(y ~ . - x - id + I(x^2) + (1 | id)),
    fit(y ~ z + g + I(x^2) + (1 | id)),
    "I(x^2)"
  )
  tab <- same(
    fit(y ~ . - g - id + factor(g) + (1 | id)),
    fit(y ~ x + z + factor(g) + (1 | id)),
    "factor(g)"
  )
  expect_true(all(c("factor(g):", "a (ref.)") %in% trimws(tab$Variable)))
  # An interaction holds the column.
  same(
    fit(y ~ (. - g - x - id) * z + I(x^2) + (1 | id)),
    fit(y ~ z + I(x^2) + z:I(x^2) + (1 | id)),
    "I(x^2)"
  )
  # The call comes first, and has the coefficient.
  dot <- fit(y ~ I(x^2) + . - x - id + (1 | id))
  expect_true("I(x^2)" %in% names(lme4::fixef(dot)))
  expect_no_warning(ao_twins(
    dot,
    fit(y ~ I(x^2) + z + g + (1 | id)),
    show_columns = c("b", "ame")
  ))
})

test_that("a lme4 fit whose term is there once keeps its numbers", {
  ao_skip("lme4", "lmerTest")
  d <- ao_dot()
  # A column of the data is dropped as well.
  d$twin <- 2 * d$z
  f <- y ~ . - x - id + I(x^2) + (1 | id)
  sign <- transform(d, y = as.integer(y > 0))
  fits <- suppressMessages(list(
    lmerTest::lmer(f, data = d),
    lme4::glmer(f, data = sign, family = binomial)
  ))
  for (fit in fits) {
    one <- .fit_without_dot(fit)
    bare <- function(x) gsub("`", "", x, fixed = TRUE)
    b <- lme4::fixef(fit)
    expect_true("`I(x^2)`" %in% names(b))
    expect_equal(lme4::fixef(one), stats::setNames(b, bare(names(b))))
    all_b <- lme4::fixef(one, add.dropped = TRUE)
    expect_identical(names(all_b)[is.na(all_b)], "twin")
    expect_equal(all_b[names(lme4::fixef(one))], lme4::fixef(one))
    expect_equal(as.matrix(vcov(one)), as.matrix(vcov(fit)), ignore_attr = TRUE)
    expect_equal(coef(summary(one)), coef(summary(fit)), ignore_attr = TRUE)
    expect_equal(predict(one, newdata = d), predict(fit))
    expect_equal(lme4::ranef(one), lme4::ranef(fit))
    expect_equal(logLik(one), logLik(fit))
    # Each column with its term.
    assign <- attr(lme4::getME(one, "X"), "assign")
    expect_identical(assign, c(0L, 1L, 2L, 2L, 4L))
  }
})

# lmer() on `d`, by formula.
ao_lmer <- function(d) {
  function(f, ...) suppressMessages(lme4::lmer(f, data = d, ...))
}

test_that("a function beside the `.` of a lme4 fit has the table of its twin", {
  ao_skip("lme4")
  d <- ao_dot()
  d$x <- exp(d$x / 2)
  fit <- ao_lmer(d)
  sums <- list("factor(g)" = "contr.sum")
  # In an interaction alone, beside an offset, under a coding of its own.
  dots <- list(
    fit(y ~ . - id + z:log(x) + (1 | id)),
    fit(y ~ . - id - g + z:factor(g) + (1 | id)),
    fit(y ~ . - id - x + log(x) + offset(z / 10) + (1 | id)),
    fit(y ~ . - id - g + factor(g) + (1 | id), contrasts = sums)
  )
  outs <- list(
    fit(y ~ x + z + g + log(x) + z:log(x) + (1 | id)),
    fit(y ~ x + z + factor(g) + z:factor(g) + (1 | id)),
    fit(y ~ z + g + log(x) + offset(z / 10) + (1 | id)),
    fit(y ~ x + z + factor(g) + (1 | id), contrasts = sums)
  )
  for (k in seq_along(dots)) {
    expect_no_warning(
      ao_twins(dots[[k]], outs[[k]], show_columns = c("b", "se", "ame"))
    )
  }
})

test_that("a formula written without its `.` keeps the model lme4 fitted", {
  ao_skip("lme4")
  d <- ao_dot()
  d$x <- exp(d$x / 2)
  d$h <- factor(rep_len(c("u", "v", "w"), nrow(d)))
  fit <- ao_lmer(d)
  # A factor coded by all its levels, beside a function that is no term of
  # its own; the square of a function; an interaction whose variables the
  # formula first names in another order.
  dots <- list(
    fit(y ~ . - id - h + g:I(x^2) + (1 | id)),
    fit(y ~ . - id - g + h:factor(g) + (1 | id)),
    fit(y ~ (. - id - x - h) * log(x) + (1 | id)),
    fit(y ~ . - id - g + g * h + (1 | id))
  )
  outs <- list(
    fit(y ~ x + z + g * I(x^2) + (1 | id)),
    fit(y ~ x + z + h * factor(g) + (1 | id)),
    fit(y ~ (z + g) * log(x) + I(log(x)^2) + (1 | id)),
    fit(y ~ x + z + g * h + (1 | id))
  )
  # The coefficients of the fit, each under its name.
  written_out <- function(dot) {
    one <- .fit_without_dot(dot)
    expect_false("." %in% all.names(formula(one)))
    b <- lapply(list(dot, one), lme4::fixef)
    expect_identical(unname(b[[2L]]), unname(b[[1L]]))
    bare <- lapply(b, function(b) gsub("`", "", names(b), fixed = TRUE))
    expect_identical(bare[[2L]], bare[[1L]])
    one
  }
  for (k in seq_along(dots)) {
    # And its predictions on the data.
    one <- written_out(dots[[k]])
    expect_equal(predict(one, newdata = d), fitted(dots[[k]]))
    ao_same_ame(dots[[k]], outs[[k]], paste("formula", k))
  }
  # At worst all the terms of the fit: lme4 drops the weights, which are
  # `1 + x`, and `g` is still coded beside them.
  one <- written_out(suppressMessages(lme4::lmer(
    y ~ . - id - h - g + g:(. - id - h - g - x - z) + (1 | id),
    data = d,
    weights = 1 + x
  )))
  expect_named(attr(lme4::getME(one, "X"), "col.dropped"), "`(weights)`")
  tab <- table_regression(dots[[1L]], show_columns = c("b", "ame"))
  expect_true(all(
    c("g \u00d7 I(x^2):", "a \u00d7 I(x^2)") %in% trimws(tab$Variable)
  ))
})

test_that("the betas of a lme4 fit with a `.` are those of its twin, or refused alike", {
  ao_skip("lme4")
  d <- ao_dot()
  d$x <- exp(d$x / 2)
  fit <- ao_lmer(d)
  betas <- function(f) {
    ao_said(
      fit(f),
      show_columns = c("b", "beta"),
      standardized = "refit",
      output = "long"
    )
  }
  dot <- betas(y ~ . - id + I(x^2) + (1 | id))
  out <- betas(y ~ x + z + g + I(x^2) + (1 | id))
  expect_true("beta" %in% out$tab$estimate_type)
  expect_identical(dot$tab$term, out$tab$term)
  expect_equal(dot$tab$estimate, out$tab$estimate, tolerance = 1e-6)
  # What the beta of a square measures is said, and nothing else.
  expect_length(out$caveat, 1L)
  expect_identical(dot$caveat, out$caveat)
  expect_length(c(dot$fallback, out$fallback), 0L)
  refused <- function(f) {
    said <- betas(f)
    expect_false("beta" %in% said$tab$estimate_type)
    expect_length(said$fallback, 1L)
    expect_match(
      said$fallback,
      "cannot be re-evaluated on z-scored data",
      fixed = TRUE
    )
  }
  refused(y ~ x + z + g + log(x) + (1 | id))
  refused(y ~ . - id + log(x) + (1 | id))
  refused(y ~ x + z + g + sqrt(x) + (1 | id))
  refused(y ~ . - id + sqrt(x) + (1 | id))
  refused(y ~ x + z + g + log(x + 10) + (1 | id))
  refused(y ~ . - id + log(x + 10) + (1 | id))
  # The function is a column of the refit in the interaction, and a call.
  refused(y ~ . - id + g:I(x^2) + (1 | id))
})

test_that("a plm whose `.` stands beside a function in an interaction has its AME", {
  ao_skip("plm")
  d <- ao_dot()
  d$x <- exp(d$x / 2)
  d$time <- factor(rep(1:10, each = 40))
  # plm itself warns when it fits a `.`.
  fit <- function(f, model) {
    suppressWarnings(
      plm::plm(f, data = d, index = c("id", "time"), model = model)
    )
  }
  for (model in c("pooling", "within", "random")) {
    expect_no_warning(ao_twins(
      fit(y ~ . - id - time + z:log(x), model),
      fit(y ~ x + z + g + log(x) + z:log(x), model),
      show_columns = c("b", "se", "ame")
    ))
  }
  # Other coefficients than the twin: the square of a function, a factor
  # coded by all its levels.
  ao_same_ame(
    fit(y ~ (. - id - time - x) * log(x), "within"),
    fit(y ~ (z + g) * log(x) + I(log(x)^2), "within")
  )
  ao_same_ame(
    fit(y ~ . - id - time + g:I(x^2), "pooling"),
    fit(y ~ x + z + g * I(x^2), "pooling")
  )
})

test_that("what a `.` takes is named in an interaction, and with another", {
  ao_skip("lme4", "plm")
  d <- ao_dot()
  d$y <- exp(d$y / 3)
  d$x <- exp(d$x / 2)
  d$w <- ao_d$w
  d$k <- as.integer(d$y)
  p <- d[setdiff(names(d), "k")]
  p$time <- factor(rep(1:10, each = 40))
  none <- function(fit, takes, lacks) {
    said <- ao_said(fit, show_columns = c("b", "ame"), output = "long")
    lo <- said$tab
    expect_false(any(is.finite(lo$estimate[lo$estimate_type == "ame"])))
    dot <- grep("the `.` of", said$caveat, fixed = TRUE, value = TRUE)
    expect_length(dot, 1L)
    expect_match(dot, takes, fixed = TRUE)
    expect_length(said$fallback, 1L)
    expect_match(said$fallback, lacks, fixed = TRUE)
  }
  # plm itself warns when it fits a `.`.
  within <- suppressWarnings(plm::plm(
    y ~ z + z:(. - id - time - w - y),
    data = p,
    index = c("id", "time"),
    weights = w,
    model = "pooling"
  ))
  expect_true("z:`(weights)`" %in% names(coef(within)))
  none(
    within,
    "takes the weights `w` as a predictor",
    "the data have no variable `(weights)`, a predictor of the model."
  )
  logged <- suppressWarnings(
    plm::plm(log(y) ~ . - id - time - w, p, index = c("id", "time"))
  )
  none(
    logged,
    "takes the response `log(y)` as a predictor",
    "the data have no variable `log(y)`, a predictor of the model."
  )
  # lme4 does not converge on a response that is its own predictor.
  both <- suppressMessages(suppressWarnings(
    lme4::lmer(log(y) ~ . - id - w - k + (1 | id), data = d, weights = w)
  ))
  none(
    both,
    "takes the response `log(y)` and the weights `w` as predictors",
    paste(
      "the data have no variables `log(y)` and `(weights)`, predictors of",
      "the model."
    )
  )
  shifted <- suppressMessages(suppressWarnings(lme4::glmer(
    k ~ . - id - w - y + (1 | id),
    data = d,
    family = poisson,
    offset = log(x)
  )))
  none(
    shifted,
    "takes the offset `log(x)` as a predictor",
    "the data have no variable `(offset)`, a predictor of the model."
  )
})

test_that("a plm reads a name that is no R name, with a `.` and without", {
  ao_skip("plm")
  d <- ao_dot()
  d$time <- factor(rep(1:10, each = 40))
  spaced <- stats::setNames(d, c("my exp", "z", "my g", "id", "y", "time"))
  at <- c("id", "time")
  for (model in c("pooling", "within")) {
    plain <- ao_ame(plm::plm(y ~ x + z + g, d, index = at, model = model))
    # plm renames the columns as data.frame() does, and warns when it fits a
    # `.`.
    fits <- suppressWarnings(list(
      plm::plm(y ~ . - id - time, spaced, index = at, model = model),
      plm::plm(y ~ my.exp + z + my.g, spaced, index = at, model = model)
    ))
    for (fit in fits) {
      a <- ao_ame(fit)
      expect_identical(a$term, c("my.exp", "z", "my.gb", "my.gc"))
      a$term <- plain$term
      ao_same(a, plain, model)
    }
  }
})
