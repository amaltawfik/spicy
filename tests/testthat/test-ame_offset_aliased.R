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
  # predict() of a gam never reads the `offset` argument, a column included.
  for (fit in list(
    mgcv::gam(cnt ~ x + g, poisson, ao_d, offset = ao_off, subset = z > 1),
    mgcv::gam(cnt ~ x + g, poisson, ao_d, offset = lo)
  )) {
    w <- expect_warning(a <- ao_ame(fit), class = "spicy_fallback")
    expect_match(
      conditionMessage(w),
      "its offset, given as the `offset` argument, is left out",
      fixed = TRUE
    )
    expect_false(any(is.finite(a$est)))
  }
  # Under the identity link the slope does not depend on it.
  ao_same(
    ao_quiet(ao_ame(mgcv::gam(y ~ x + g, data = ao_d, offset = lo))),
    ao_quiet(ao_ame(mgcv::gam(y ~ x + g + offset(lo), data = ao_d))),
    "gam, identity"
  )
  # A mixed glmmTMB fit, whose predict() fails on the vector: the table
  # stands, without the AME.
  fit <- glmmTMB::glmmTMB(
    cnt ~ x + g + (1 | id),
    ao_dn,
    poisson,
    offset = ao_off
  )
  seen <- character()
  a <- withCallingHandlers(ao_ame(fit), spicy_warning = function(w) {
    seen <<- c(seen, class(w)[1L])
    invokeRestart("muffleWarning")
  })
  expect_true("spicy_fallback" %in% seen)
  expect_false(any(is.finite(a$est)))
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
