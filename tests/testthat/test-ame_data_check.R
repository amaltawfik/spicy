# The AME is taken on the data of the fit (.ame_data_check()):
# marginaleffects reads the data again when the table is built, so a data
# frame changed after the fit (rows dropped, values recoded) refuses the
# AME with a spicy_fallback warning and leaves the coefficients as they
# are. On unchanged data the AME is the one computed without the check,
# in every case where the data of the fit legitimately differ from the
# data frame (missing values, subset, weights, offsets, transforms, data
# built in the call, fits made in a function).

skip_if_no_adc <- function() {
  skip_if_not_installed("marginaleffects", minimum_version = "1.0.0")
}

adc_data <- function(n = 200, seed = 20261120) {
  set.seed(seed)
  d <- data.frame(
    x = stats::rnorm(n),
    z = stats::runif(n, 1, 3),
    g = factor(sample(c("a", "b", "c"), n, TRUE)),
    id = factor(rep(seq_len(20), length.out = n)),
    w = stats::runif(n, 0.5, 2),
    e = stats::runif(n, 1, 4)
  )
  u <- stats::rnorm(20)[as.integer(d$id)]
  d$y <- 1 + 0.5 * d$x + 0.3 * d$z^2 + as.numeric(d$g) / 4 + u + stats::rnorm(n)
  d$yb <- stats::rbinom(n, 1, stats::plogis(0.6 * d$x - 0.2 * d$z + u))
  d$cnt <- stats::rpois(n, exp(0.2 * d$x) * d$e)
  d$ord <- cut(
    d$y + stats::rnorm(n),
    3,
    labels = c("lo", "mid", "hi"),
    ordered_result = TRUE
  )
  d
}

# The long table of a fit with its B and AME rows, and the classes of
# the warnings it raised (muffled).
adc_run <- function(fit, ...) {
  cls <- character()
  lo <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long",
      ...
    )),
    warning = function(w) {
      cls <<- c(cls, class(w))
      invokeRestart("muffleWarning")
    }
  )
  a <- lo[lo$estimate_type == "ame" & !(lo$is_reference %in% TRUE), ]
  b <- lo[lo$estimate_type != "ame" & !(lo$is_reference %in% TRUE), ]
  list(
    ame = stats::setNames(a$estimate, paste(a$term, a$outcome_level)),
    b = stats::setNames(b$estimate, paste(b$term, b$outcome_level)),
    warnings = cls
  )
}

# The same without the data check, as before it existed.
adc_run_unchecked <- function(fit, ...) {
  testthat::local_mocked_bindings(
    .ame_data_check = function(model, data) NULL,
    .package = "spicy"
  )
  adc_run(fit, ...)
}

# The messages of the warnings of a table with the AME.
adc_said <- function(models, ...) {
  out <- character()
  withCallingHandlers(
    table_regression(models, show_columns = c("b", "ame"), ...),
    warning = function(w) {
      out <<- c(out, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  out
}

# Each of `fits` has one warning, of the title `titles[k]`: the name of the
# model is at its `%s` in the table of all, and nothing in a table of one.
expect_model_named <- function(fits, titles, ...) {
  named <- adc_said(fits, ...)
  expect_length(named, length(fits))
  for (k in seq_along(fits)) {
    where <- sprintf(" (%s)", names(fits)[k])
    expect_match(named[k], sprintf(titles[k], where), fixed = TRUE)
    alone <- adc_said(fits[[k]], ...)
    expect_length(alone, 1L)
    expect_match(alone, sprintf(titles[k], ""), fixed = TRUE)
  }
}

# The data changed after the fit: the AME is refused with its reason,
# the coefficients are those of the fit.
expect_ame_refused <- function(r, b_ref) {
  expect_true("spicy_fallback" %in% r$warnings)
  expect_true(length(r$ame) == 0L || all(is.na(r$ame)))
  expect_equal(r$b, b_ref, tolerance = 1e-10)
}

# The data are those of the fit: the AME comes out, equal to the one
# computed without the check, and no fallback warning is raised.
expect_ame_kept <- function(fit, ...) {
  r <- adc_run(fit, ...)
  expect_false("spicy_fallback" %in% r$warnings)
  expect_gt(length(r$ame), 0L)
  expect_true(all(is.finite(r$ame)))
  expect_equal(r$ame, adc_run_unchecked(fit, ...)$ame, tolerance = 1e-10)
  invisible(r)
}

adc_message <- function(fit, ...) {
  w <- NULL
  withCallingHandlers(
    table_regression(fit, show_columns = c("b", "ame"), ...),
    spicy_fallback = function(c) {
      w <<- conditionMessage(c)
      invokeRestart("muffleWarning")
    }
  )
  w
}


# ---- (a) rows dropped, (b) values changed, (c) unchanged, by class ---------

adc_classes <- list(
  lm = list(
    pkgs = NULL,
    fit = quote(lm(y ~ x + I(z^2) + g, data = d))
  ),
  glm_logit = list(
    pkgs = NULL,
    fit = quote(glm(yb ~ x + z, family = binomial, data = d))
  ),
  lmer = list(
    pkgs = "lme4",
    fit = quote(lme4::lmer(y ~ x + z + (1 | id), data = d))
  ),
  polr = list(
    pkgs = "MASS",
    fit = quote(MASS::polr(ord ~ x + z, data = d, Hess = TRUE))
  ),
  feols = list(
    pkgs = "fixest",
    fit = quote(fixest::feols(y ~ x + z | g, data = d)),
    # The design of a fixest fit is made again, its coding included.
    says = "the data of the fit are no longer those it was fitted on."
  )
)

for (cl in names(adc_classes)) {
  local({
    spec <- adc_classes[[cl]]
    test_that(paste0("the AME of a ", cl, " follows the data of the fit"), {
      skip_if_no_adc()
      for (p in spec$pkgs) {
        skip_if_not_installed(p)
      }
      d <- adc_data()
      fit <- suppressMessages(eval(spec$fit))
      # (c) unchanged data: the AME of before the check.
      ref <- expect_ame_kept(fit)
      d0 <- d

      # (a) rows dropped after the fit.
      d <- d0[-(1:10), ]
      r <- adc_run(fit)
      expect_ame_refused(r, ref$b)
      m <- adc_message(fit)
      expect_match(m, "190 rows now, 200 when fitted", fixed = TRUE)
      expect_match(m, "probably modified after the model was fitted")

      # (b) the values of a predictor changed, as many rows.
      d <- d0
      d$x <- d$x * 2
      r <- adc_run(fit)
      expect_ame_refused(r, ref$b)
      expect_match(
        adc_message(fit),
        spec$says %||% "predictions on the data of the fit no longer match",
        fixed = TRUE
      )

      # The data restored: the AME is back.
      d <- d0
      expect_equal(adc_run(fit)$ame, ref$ame, tolerance = 1e-10)
    })
  })
}

test_that("the AME of a svyglm is taken on the design, whatever the data frame", {
  skip_if_no_adc()
  skip_if_not_installed("survey")
  d <- adc_data()
  des <- survey::svydesign(id = ~1, weights = ~w, data = d)
  fit <- survey::svyglm(y ~ x + I(z^2), design = des)
  ref <- expect_ame_kept(fit)
  # The design holds its own copy of the data: changing the data frame
  # after the fit changes neither the AME nor the coefficients.
  d <- d[-(1:10), ]
  r <- adc_run(fit)
  expect_false("spicy_fallback" %in% r$warnings)
  expect_equal(r$ame, ref$ame, tolerance = 1e-10)
  d$x <- d$x * 2
  expect_equal(adc_run(fit)$ame, ref$ame, tolerance = 1e-10)
})

test_that("one warning per model, the other models keep their AME", {
  skip_if_no_adc()
  d <- adc_data()
  f1 <- lm(y ~ x + I(z^2), data = d)
  d2 <- d
  f2 <- glm(yb ~ x + z, family = binomial, data = d2)
  ref <- adc_run(f2)$ame
  d <- d[-(1:10), ]
  n <- 0L
  lo <- withCallingHandlers(
    as.data.frame(table_regression(
      list(f1, f2),
      show_columns = c("b", "ame"),
      output = "long"
    )),
    spicy_fallback = function(c) {
      n <<- n + 1L
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(n, 1L)
  a <- lo[lo$estimate_type == "ame" & !is.na(lo$estimate), ]
  expect_setequal(unique(a$model_id), "M2")
  expect_equal(unname(a$estimate), unname(ref), tolerance = 1e-10)
})

test_that("the AME warnings of a table of several models name the model", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("survey")
  d <- adc_data()
  d$at0 <- pmax(0, d$x)
  own <- d
  des <- survey::svydesign(id = ~1, weights = ~w, data = own)
  fits <- list(
    changed = lm(y ~ x + I(z^2), data = d),
    jump = lm(y ~ x + I(w > 1), data = own),
    edge = lm(y ~ sqrt(at0) + z, data = own),
    partial = survey::svyglm(y ~ x + z, design = des)
  )
  d <- d[-(1:10), ]
  # A prediction that leaves part of the model out.
  eta <- fits$partial$linear.predictors
  fits$partial$linear.predictors <- eta + own$z
  text <- c(
    "AME of this `lm` fit%s not computed: the data of the fit are",
    "No AME for `w`%s: the prediction of the model jumps",
    "No AME for `at0`%s: the prediction of the model does not exist",
    "The AME of this model%s cannot be computed."
  )
  expect_model_named(fits, text)
  # Without names, the header of the model; stacked as side by side.
  numbered <- adc_said(unname(fits[3:2]))
  expect_length(numbered, 2L)
  expect_match(numbered[1L], sprintf(text[3L], " (Model 1)"), fixed = TRUE)
  expect_match(numbered[2L], sprintf(text[2L], " (Model 2)"), fixed = TRUE)
})

test_that("the AME warnings of one class name the model too", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("MASS")
  skip_if_not_installed("fixest")
  skip_if_not_installed("survey")
  withr::local_package("fixest")
  d <- adc_data()
  d$one <- 1
  coded <- d
  stats::contrasts(coded$g) <- stats::contr.treatment(3, base = 2)
  des <- survey::svydesign(id = ~id, weights = ~w, data = d)
  fits <- list(
    curve = nls(
      y ~ a + b * x * (g == "a"),
      d,
      subset = g == "a",
      start = c(a = 0, b = 0)
    ),
    rank = lm(y ~ g + I(x * as.integer(g)), data = coded),
    shift = MASS::polr(ord ~ one:z + offset(x), data = d, Hess = TRUE),
    cuts = survey::svyolr(ord ~ x + z, design = survey::as.svrepdesign(des)),
    slopes = feols(y ~ i(g, x), data = d)
  )
  # A variance that names the cut-points otherwise.
  terms <- sub("lo|mid", "cut", colnames(fits$cuts$var), fixed = TRUE)
  dimnames(fits$cuts$var) <- list(terms, terms)
  expect_model_named(
    fits,
    c(
      "No AME for `g` in this `nls` fit%s.",
      "No AME for `g`%s: another term reads the order of its levels",
      "The AME of this model with an offset%s cannot be computed.",
      "The AME of this model%s cannot be computed.",
      "No AME shown%s for `g` (level b), "
    )
  )
})

test_that("the AME warnings of a cluster-robust variance name the model", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("lme4")
  d <- adc_data()
  fits <- list(
    line = lm(y ~ x + z, data = d),
    odds = glm(yb ~ x + z, family = binomial, data = d),
    groups = lme4::lmer(y ~ x + z + (1 | id), data = d)
  )
  local_mocked_bindings(
    linear_contrast = function(...) stop("synthetic failure"),
    .package = "clubSandwich"
  )
  expect_model_named(
    fits,
    c(
      "AME-Satterthwaite computation failed unexpectedly%s; falling back",
      "The Satterthwaite df of the AME could not be computed%s; falling back",
      "The df of the AME contrasts of this `lmerMod` fit%s could not be"
    ),
    vcov = "CR2",
    cluster = ~id
  )
})


# ---- The data of the fit differ from the data frame, legitimately ---------

test_that("missing values dropped by the fit keep the AME", {
  skip_if_no_adc()
  d <- adc_data()
  d$x[c(3, 7, 11)] <- NA
  expect_ame_kept(lm(y ~ x + I(z^2), data = d))
  expect_ame_kept(lm(y ~ x + I(z^2), data = d, na.action = stats::na.exclude))
  expect_ame_kept(
    glm(yb ~ x + z, binomial, data = d, na.action = stats::na.exclude)
  )
})

test_that("a subset, weights and zero weights keep the AME", {
  skip_if_no_adc()
  d <- adc_data()
  expect_ame_kept(lm(y ~ x + I(z^2), data = d, subset = g != "a"))
  expect_ame_kept(lm(y ~ x + I(z^2), data = d, weights = w))
  d$w[1:5] <- 0
  expect_ame_kept(lm(y ~ x + I(z^2), data = d, weights = w))
  expect_ame_kept(suppressWarnings(
    glm(yb ~ x + z, quasibinomial, data = d, weights = w)
  ))
})

test_that("an offset keeps the AME, in the formula or as an argument", {
  skip_if_no_adc()
  d <- adc_data()
  expect_ame_kept(glm(cnt ~ x + z + offset(log(e)), poisson, data = d))
  expect_ame_kept(glm(cnt ~ x + z, poisson, data = d, offset = log(e)))
  skip_if_not_installed("MASS")
  # predict() of a polr leaves the offset out of a prediction on data:
  # its rows are counted, its predictions not compared.
  expect_ame_kept(MASS::polr(ord ~ x + offset(z / 3), data = d, Hess = TRUE))
})

test_that("an lme4 offset given as an argument: the warning says to put it in the formula", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("lme4")
  d <- adc_data()
  # predict() of lme4 leaves an `offset =` argument out of a prediction
  # on data: the AME is refused, and the warning names the cause.
  fits <- list(
    lme4::glmer(cnt ~ x + (1 | id), d, poisson, offset = log(e)),
    lme4::lmer(y ~ x + (1 | id), d, offset = z)
  )
  for (fit in fits) {
    w <- character()
    withCallingHandlers(
      table_regression(fit, show_columns = c("b", "ame")),
      warning = function(e) {
        w <<- c(w, conditionMessage(e))
        invokeRestart("muffleWarning")
      }
    )
    w <- paste(w, collapse = "\n")
    expect_match(w, "given as the `offset` argument", fixed = TRUE)
    expect_match(w, "Write the offset in the formula", fixed = TRUE)
    expect_no_match(w, "probably modified", fixed = TRUE)
  }
  # Written in the formula, the AME is computed, and it is the AME of
  # the same model computed by marginaleffects.
  ff <- lme4::glmer(cnt ~ x + offset(log(e)) + (1 | id), d, poisson)
  out <- adc_run(ff, ame_re = "conditional")
  expect_length(out$warnings, 0L)
  # marginaleffects warns that its standard errors leave the random
  # effects out: only its estimate is compared here.
  ref <- suppressWarnings(marginaleffects::avg_slopes(ff, variables = "x"))
  expect_equal(
    unname(out$ame[startsWith(names(out$ame), "x")]),
    ref$estimate,
    tolerance = 1e-8
  )
})

test_that("transformations in the formula keep the AME", {
  skip_if_no_adc()
  skip_if_not_installed("splines")
  d <- adc_data()
  expect_ame_kept(lm(
    y ~ log(z) + poly(x, 2) + splines::ns(z, 2) + I(x^3),
    data = d
  ))
})

test_that("data built in the call, under another name or in a function keep the AME", {
  skip_if_no_adc()
  d <- adc_data()
  expect_ame_kept(lm(y ~ x + I(z^2), data = d[d$g != "a", ]))
  expect_ame_kept(lm(y ~ x + I(z^2), data = subset(d, g != "b")))
  dd <- d
  expect_ame_kept(lm(y ~ x + I(z^2), data = dd))
  fit_in <- function(data) lm(y ~ x + I(z^2), data = data)
  expect_ame_kept(fit_in(d))
  # A data frame built in the call is built again from the current
  # data: a change to them is seen.
  fit <- lm(y ~ x + I(z^2), data = d[d$g != "a", ])
  b <- adc_run(fit)$b
  d$x <- d$x + 1
  expect_ame_refused(adc_run(fit), b)
})

test_that("a predictor kept outside the data has its AME, as a column has", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  d <- adc_data()
  out <- d$z
  d$inside <- out
  calls <- list(
    quote(lm(y ~ x + I(V^2), data = d)),
    quote(glm(yb ~ x + V, family = binomial, data = d)),
    # Held at the mean of all the rows of the data.
    quote(glm(yb ~ x + I(V - mean(V)) + I((V - mean(V))^2), binomial, d)),
    quote(MASS::rlm(y ~ x + V, data = d)),
    quote(MASS::polr(ord ~ x + V, data = d, Hess = TRUE)),
    quote(lme4::lmer(y ~ x + V + (1 | id), data = d))
  )
  for (lost in list(integer(), c(3, 7, 11))) {
    # The variable is longer than the rows of the fit.
    d$x[lost] <- NA
    for (cl in if (length(lost)) calls else calls[1:2]) {
      twin <- eval(do.call(substitute, list(cl, list(V = quote(inside)))))
      want <- adc_run(twin)$ame
      fit <- eval(do.call(substitute, list(cl, list(V = quote(out)))))
      got <- expect_ame_kept(fit)
      expect_length(got$warnings, 0L)
      expect_equal(unname(got$ame), unname(want), tolerance = 1e-8)
    }
  }
})

test_that("mixed, multinomial, ordinal and zero-inflated fits keep the AME", {
  skip_if_no_adc()
  d <- adc_data()
  if (requireNamespace("lme4", quietly = TRUE)) {
    expect_ame_kept(lme4::glmer(yb ~ x + z + (1 | id), binomial, data = d))
  }
  if (requireNamespace("nnet", quietly = TRUE)) {
    expect_ame_kept(nnet::multinom(g ~ x + z, data = d, trace = FALSE))
  }
  if (requireNamespace("ordinal", quietly = TRUE)) {
    expect_ame_kept(ordinal::clm(ord ~ x + z, data = d))
  }
  if (requireNamespace("pscl", quietly = TRUE)) {
    expect_ame_kept(pscl::zeroinfl(cnt ~ x + z | 1, data = d))
  }
  succeed()
})


# ---- Rows renamed, data gone ----------------------------------------------

test_that("rows renamed after the fit keep the Satterthwaite AME of an lm", {
  skip_if_no_adc()
  skip_if_not_installed("clubSandwich")
  d <- adc_data()
  fit <- lm(y ~ x + I(z^2), data = d)
  ref <- adc_run(fit, vcov = "CR2", cluster = d$id)
  rownames(d) <- paste0("r", seq_len(nrow(d)))
  # The same values in the same order: the AME is computed, without the
  # fallback of an unexpected failure.
  r <- adc_run(fit, vcov = "CR2", cluster = d$id)
  expect_false("spicy_fallback" %in% r$warnings)
  expect_equal(r$ame, ref$ame, tolerance = 1e-10)
})

test_that("an lm whose data frame is gone keeps the AME its model frame gives", {
  skip_if_no_adc()
  e <- new.env()
  e$d_gone <- adc_data()
  fit <- eval(quote(lm(y ~ x + z + g, data = d_gone)), e)
  ref <- adc_run(fit)$ame
  rm("d_gone", envir = e)
  # The model frame holds every variable: the AME is the one of the fit.
  r <- adc_run(fit)
  expect_identical(sum(r$warnings == "spicy_fallback"), 1L)
  expect_match(adc_message(fit), "computed on the model frame", fixed = TRUE)
  expect_equal(r$ame, ref, tolerance = 1e-10)
})

test_that("a transformed predictor whose data frame is gone refuses the AME", {
  skip_if_no_adc()
  e <- new.env()
  e$d_gone <- adc_data()
  fit <- eval(quote(lm(y ~ x + I(z^2), data = d_gone)), e)
  b <- adc_run(fit)$b
  rm("d_gone", envir = e)
  # The model frame holds z^2, not z: marginaleffects took the AME of z
  # on the squares.
  expect_ame_refused(adc_run(fit), b)
  m <- adc_message(fit)
  expect_match(m, "the data of the fit are no longer found", fixed = TRUE)
  expect_match(m, "probably removed or renamed", fixed = TRUE)
})


# The tables of `cl`, a call whose data are `d_gone`, before and after
# the data frame is removed.
adc_gone <- function(cl) {
  e <- list2env(list(d_gone = adc_data()), new.env(parent = globalenv()))
  fit <- suppressMessages(eval(cl, e))
  there <- adc_run(fit)
  rm("d_gone", envir = e)
  list(fit = fit, there = there, gone = adc_run(fit))
}

test_that("the AME are refused when the model frame does not hold a predictor", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("lme4")
  # The absolute values were taken for x, and gave the fitted values back.
  calls <- list(
    `I(abs(x))` = quote(lm(y ~ I(abs(x)) + z, data = d_gone)),
    `I(x > 0.2)` = quote(glm(yb ~ I(x > 0.2) + z, binomial, data = d_gone)),
    `pmin(x, 1)` = quote(lm(y ~ pmin(x, 1) + z, data = d_gone)),
    `I(abs(x))` = quote(
      lme4::lmer(y ~ I(abs(x)) + z + (1 | id), data = d_gone)
    )
  )
  for (i in seq_along(calls)) {
    r <- adc_gone(calls[[i]])
    expect_gt(length(r$there$ame), 0L)
    expect_ame_refused(r$gone, r$there$b)
    m <- adc_message(r$fit)
    expect_match(
      m,
      sprintf(
        "keeps `%s`, from which `x` cannot be read back",
        names(calls)[i]
      ),
      fixed = TRUE
    )
    expect_match(m, "probably removed or renamed", fixed = TRUE)
  }
})

test_that("the AME are kept when the model frame gives each predictor back", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("lme4")
  calls <- list(
    quote(lm(y ~ log(z + 1) + x + I(x^2), data = d_gone)),
    quote(glm(yb ~ scale(x) + factor(g) + sqrt(z), binomial, data = d_gone)),
    quote(glm(cnt ~ x + offset(log(e)), poisson, data = d_gone)),
    quote(lme4::lmer(y ~ log(z) * x + (1 | id), data = d_gone))
  )
  for (cl in calls) {
    r <- adc_gone(cl)
    expect_identical(sum(r$gone$warnings == "spicy_fallback"), 1L)
    expect_match(adc_message(r$fit), "on the model frame", fixed = TRUE)
    expect_gt(length(r$gone$ame), 0L)
    expect_false(anyNA(r$gone$ame))
    expect_equal(r$gone$ame, r$there$ame, tolerance = 1e-6)
  }
})

test_that("a fit without `data` whose constant has changed refuses the AME", {
  skip_on_cran()
  skip_if_no_adc()
  d <- adc_data()
  m <- 0.2
  fit <- with(d, lm(y ~ z + I(x > m)))
  ref <- adc_run(fit)
  expect_gt(length(ref$ame), 0L)
  m <- 0.6
  expect_ame_refused(adc_run(fit), ref$b)
  msg <- adc_message(fit)
  expect_match(msg, "keeps `I(x > m)`", fixed = TRUE)
  expect_match(msg, "its variables in a data frame, `data =`", fixed = TRUE)
})

test_that("a gam takes its AME on its data, not on its model frame", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("mgcv")
  # The model frame holds x^2, which was taken for x.
  ws <- globalenv()
  assign("spicy_adc_gam", adc_data(), envir = ws)
  withr::defer(rm("spicy_adc_gam", envir = ws))
  fit <- mgcv::gam(y ~ I(x^2) + z, data = spicy_adc_gam)
  expect_no_warning(r <- adc_run(fit))
  x <- spicy_adc_gam$x
  expect_equal(
    r$ame[["I(x^2) NA"]],
    2 * coef(fit)[["I(x^2)"]] * mean(x),
    tolerance = 1e-6
  )
  # Another data frame of that name: the model frame, which holds log(z)
  # and not x.
  held <- mgcv::gam(y ~ log(z) + x, data = spicy_adc_gam)
  ref <- adc_run(held)$ame
  assign("spicy_adc_gam", transform(spicy_adc_gam, z = z + 1), envir = ws)
  expect_equal(adc_run(held)$ame, ref, tolerance = 1e-6)
  expect_ame_refused(adc_run(fit), r$b)
  expect_match(adc_message(fit), "keeps `I(x^2)`", fixed = TRUE)
})

test_that("a warning of the `data` call is not a missing data frame", {
  skip_on_cran()
  skip_if_no_adc()
  d <- adc_data()
  fit <- suppressWarnings(
    lm(y ~ I(abs(x)) + z, data = transform(d, l = log(x)))
  )
  ref <- adc_run(lm(y ~ I(abs(x)) + z, data = d))
  expect_equal(adc_run(fit)$ame, ref$ame, tolerance = 1e-8)
  expect_false(attr(.ame_model_data(fit), "spicy_model_frame"))
})

test_that("a character constant of the formula is not asked for its AME", {
  skip_on_cran()
  skip_if_no_adc()
  d <- adc_data()
  lv <- c("a", "b")
  expect_no_warning(
    tab <- table_regression(
      lm(y ~ I(g %in% lv) + x, data = d),
      show_columns = c("b", "ame")
    )
  )
  expect_s3_class(tab, "spicy_regression_table")
})

test_that("the terms that give a variable back one for one are recognized", {
  back <- function(e) .ame_gives_back(str2lang(e), "x", c("x", "z"))
  yes <- c(
    "x",
    "(x)",
    "-x",
    "I(x)",
    "log(x + 1)",
    "base::log(x, 2)",
    "factor(x, levels = lv)",
    "I(m - 2 * x)",
    "scale(x / 10)"
  )
  no <- c(
    "z",
    "2",
    "abs(x)",
    "x^2",
    "x > 1",
    "2 / x",
    "x + z",
    "z * x",
    "log(abs(x))",
    "log(2, x)",
    "x %in% lv",
    "poly(x, 2)",
    "(function(u) u)(x)"
  )
  expect_identical(vapply(yes, back, NA, USE.NAMES = FALSE), !logical(9))
  expect_identical(vapply(no, back, NA, USE.NAMES = FALSE), logical(13))
})


# ---- A factor with a level no row holds -----------------------------------

test_that("a factor with an empty level gets the AME of its observed levels", {
  skip_if_no_adc()
  skip_if_not_installed("numDeriv")
  d <- adc_data()
  d$g <- factor(d$g, levels = c("a", "b", "c", "zz"))
  dd <- droplevels(d)
  oracle <- function(f, linkinv) {
    b <- stats::coef(f)
    b <- b[!is.na(b)]
    ame_oracle(
      ame_prep_rhs(~ x + g, dd),
      ame_pf_link(linkinv),
      b,
      stats::vcov(f)[names(b), names(b)],
      dd,
      c("x", "g")
    )
  }
  f <- lm(y ~ x + g, data = d)
  expect_ame_matches(ame_spicy(f), oracle(f, identity))
  f <- glm(yb ~ x + g, family = binomial, data = d)
  expect_ame_matches(ame_spicy(f), oracle(f, stats::plogis))
  skip_if_not_installed("lme4")
  f <- suppressMessages(lme4::lmer(y ~ x + g + (1 | id), data = d))
  b <- lme4::fixef(f)
  expect_ame_matches(
    ame_spicy(f),
    ame_oracle(
      ame_prep_rhs(~ x + g, dd),
      ame_pf_link(identity),
      b,
      as.matrix(stats::vcov(f))[names(b), names(b)],
      dd,
      c("x", "g")
    )
  )
})

test_that("the warning of a failed AME says which empty level to drop", {
  skip_if_no_adc()
  d <- adc_data()
  d$g <- factor(d$g, levels = c("a", "b", "c", "zz"))
  m <- .ame_empty_level_hint(.ame_drop_empty_levels(lm(y ~ x + g, d), d))
  expect_match(m, "levels without observations (`g`: \"zz\")", fixed = TRUE)
  expect_match(m, "`droplevels()` before fitting", fixed = TRUE)
})

test_that("a matrix response kept outside the data has its AME", {
  # The same fits with the response in the data, which had their AME.
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  skip_if_not_installed("marginaleffects", "1.0.0")
  d <- MASS::birthwt
  d$race <- factor(d$race)
  d$ones <- d$low + 1L
  d$zeros <- d$smoke + 1L
  visits <- factor(pmin(d$ftv, 2))
  Y <- unname(stats::model.matrix(~ 0 + visits))
  colnames(Y) <- c("none", "one", "more")
  trials <- cbind(d$ones, d$zeros)
  ame <- function(fit) {
    out <- table_regression(
      fit,
      show_columns = c("b", "ame"),
      output = "long"
    )
    out <- out[out$estimate_type %in% "ame", ]
    out[c("estimate", "std.error")]
  }
  same <- function(outside, inside) {
    expect_no_warning(a <- ame(outside))
    b <- ame(inside)
    expect_gt(nrow(b), 0L)
    expect_equal(a$estimate, b$estimate, tolerance = 1e-6)
    expect_equal(a$std.error, b$std.error, tolerance = 1e-3)
  }

  d$visits <- visits
  d$visits <- factor(d$visits, labels = c("none", "one", "more"))
  same(
    nnet::multinom(Y ~ lwt + race, data = d, trace = FALSE),
    nnet::multinom(visits ~ lwt + race, data = d, trace = FALSE)
  )
  same(
    glm(trials ~ lwt + race, data = d, family = binomial),
    glm(cbind(ones, zeros) ~ lwt + race, data = d, family = binomial)
  )
  skip_if_not_installed("lme4")
  same(
    lme4::glmer(trials ~ age + (1 | race), data = d, family = binomial),
    lme4::glmer(
      cbind(ones, zeros) ~ age + (1 | race),
      data = d,
      family = binomial
    )
  )
  skip_if_not_installed("glmmTMB")
  same(
    glmmTMB::glmmTMB(trials ~ age + (1 | race), data = d, family = binomial),
    glmmTMB::glmmTMB(
      cbind(ones, zeros) ~ age + (1 | race),
      data = d,
      family = binomial
    )
  )
})

test_that("a dynlm with a lag or a difference says that they drop rows", {
  skip_on_cran()
  skip_if_no_adc()
  # A dynlm is an lm whose formula calls L() and d(): built by hand.
  L <- function(x, k) c(rep(NA, k), x[seq_len(length(x) - k)])
  d <- function(x) c(NA, diff(x))
  series <- data.frame(u = cumsum(sin(1:60)), v = cos(1:60 * 1.7))
  as_dynlm <- function(formula) {
    fit <- lm(formula, data = series)
    class(fit) <- c("dynlm", "lm")
    fit
  }
  for (f in list(u ~ L(u, 1) + v, d(u) ~ v)) {
    expect_warning(
      out <- table_regression(
        as_dynlm(f),
        show_columns = c("b", "ame"),
        output = "long"
      ),
      "its lags or differences (`L()`, `d()`) drop rows of the series",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_gt(nrow(out), 0L)
    expect_false("ame" %in% out$estimate_type)
  }
  # Without a lag or a difference, or with a lag of 0, which drops no row,
  # the AME of the lm.
  for (f in list(u ~ v, u ~ L(v, 0))) {
    run <- adc_run(as_dynlm(f))
    expect_length(run$warnings, 0L)
    expect_equal(
      unname(run$ame),
      stats::coef(lm(u ~ v, data = series))[["v"]],
      tolerance = 1e-6
    )
  }
  # A fit without `data`: the length of its first variable.
  bare <- local({
    u <- series$u
    v <- series$v
    list(lm(u ~ L(v, 0)), lm(u ~ L(v, 1)))
  })
  expect_true(.dynlm_keeps_rows(bare[[1L]]))
  expect_false(.dynlm_keeps_rows(bare[[2L]]))
})

test_that("a constant kept outside the data of with() leaves the AME right", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("marginaleffects", "1.0.0")
  withr::local_options(marginaleffects_modeldata_from_environment = TRUE)
  d <- adc_data()
  m <- stats::median(d$x)
  knots <- stats::quantile(d$x, c(0.3, 0.7))
  ame <- function(fit) {
    out <- table_regression(
      fit,
      show_columns = c("b", "ame", "ame_se"),
      output = "long"
    )
    out <- out[out$estimate_type %in% "ame", ]
    out[c("term", "estimate", "std.error")]
  }
  calls <- list(
    quote(lm(y ~ I(x > m) + g)),
    quote(glm(yb ~ I(x - m) + g, family = binomial)),
    # Several numbers, and a constant before the first variable.
    quote(lm(y ~ splines::ns(x, knots = knots) + g)),
    quote(lm(I(m * y) ~ I(x^2) + g))
  )
  for (cl in calls) {
    with_data <- cl
    with_data$data <- quote(d)
    # Only the reason of the empty cells of `I(x > m)`.
    step <- ">" %in% all.names(cl)
    n_step <- 0L
    expect_no_warning(withCallingHandlers(
      {
        got <- ame(eval(cl, d))
        ref <- ame(eval(with_data))
      },
      spicy_undefined_stat = function(w) {
        n_step <<- n_step + 1L
        invokeRestart("muffleWarning")
      }
    ))
    expect_identical(n_step, if (step) 2L else 0L)
    expect_gt(sum(!is.na(got$estimate)), 1L)
    expect_equal(got, ref, tolerance = 1e-6)
  }
})

test_that("a threshold term before its variable does not take its column", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("mgcv")
  # The model frame holds `I(x > 0.2)` and x: insight names both x, and the
  # slope of x was the effect of the threshold.
  calls <- list(
    quote(lm(y ~ z + I(x > 0.2) + x, data = d_gone)),
    quote(glm(yb ~ z + I(x > 0.2) + x, binomial, data = d_gone)),
    quote(mgcv::gam(y ~ z + I(x > 0.2) + x, data = d_gone))
  )
  for (cl in calls) {
    r <- adc_gone(cl)
    expect_true("spicy_undefined_stat" %in% r$gone$warnings)
    expect_true(is.na(r$gone$ame[["x NA"]]))
    expect_false(is.na(r$gone$ame[["z NA"]]))
    expect_equal(r$gone$ame, r$there$ame, tolerance = 1e-6)
  }
  # The same column gives the slope of a variable entered twice.
  r <- adc_gone(quote(lm(y ~ z + I(x^2) + x, data = d_gone)))
  expect_false(anyNA(r$gone$ame[c("x NA", "z NA")]))
  expect_equal(r$gone$ame, r$there$ame, tolerance = 1e-6)
})

test_that("a column taken out of a data frame has no AME, and the reason is named", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("lme4")
  d <- adc_data()
  # Other x and y beside the data: the AME of `d$x` was 0.
  x <- rev(d$x)
  y <- d$y
  fits <- list(
    `d$x` = lm(d$y ~ d$x),
    `d[["x"]]` = lm(d$y ~ log(d$z) + d[["x"]]),
    `d[, "x"]` = glm(yb ~ d[, "x"] + z, family = binomial, data = d),
    `d$x` = lme4::lmer(y ~ d$x + z + (1 | id), data = d),
    `with(d, x)` = lm(y ~ z + with(d, x), data = d)
  )
  names(fits)[2L] <- "d$z"
  for (i in seq_along(fits)) {
    b <- if (isS4(fits[[i]])) lme4::fixef(fits[[i]]) else coef(fits[[i]])
    r <- adc_run(fits[[i]])
    expect_ame_refused(r, r$b)
    expect_equal(unname(r$b[seq_along(b)]), unname(b), tolerance = 1e-8)
    msg <- adc_message(fits[[i]])
    expect_match(
      msg,
      sprintf("its formula reads `%s`, a column taken out", names(fits)[i]),
      fixed = TRUE
    )
    expect_match(msg, "Write the names of the variables", fixed = TRUE)
  }
  expect_ame_refused(
    adc_run(fits[[1L]], vcov = "CR2", cluster = d$id),
    adc_run(fits[[1L]])$b
  )
  # An extracted constant is no such column.
  p <- list(at = c(-0.5, 0.5))
  r <- adc_run(lm(y ~ splines::ns(x, knots = p$at) + z, data = d))
  ref <- adc_run(lm(y ~ splines::ns(x, knots = c(-0.5, 0.5)) + z, data = d))
  expect_gt(length(ref$ame), 0L)
  expect_length(ref$ame, 2L)
  expect_equal(sort(unname(r$ame)), sort(unname(ref$ame)), tolerance = 1e-8)
  # Nor is the column of a matrix.
  expect_null(.ame_formula_extracts(lm(y ~ poly(x, 2)[, 1] + z, data = d)))
  # A fit without terms, or whose data frame is gone: another reason.
  expect_null(.ame_formula_extracts(list()))
  e <- new.env()
  e$dd <- d
  fit <- eval(quote(lm(dd$y ~ dd$x)), e)
  rm("dd", envir = e)
  expect_null(.ame_formula_extracts(fit))
})

test_that("every table says that its AME are computed on the model frame", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("lme4")
  skip_if_not_installed("clubSandwich")
  # Fitted on data local to a function, by a formula written outside it.
  local_fit <- function(form, fun = stats::lm, ...) {
    adc_local <- adc_data()
    fun(form, data = adc_local, ...)
  }
  text <- "computed on the model frame: the data of the fit were not all found"
  heard <- function(fit, ...) {
    msg <- character()
    out <- withCallingHandlers(
      as.data.frame(suppressMessages(table_regression(
        fit,
        show_columns = c("b", "ame"),
        output = "long",
        ...
      ))),
      warning = function(w) {
        msg <<- c(msg, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    out <- out[out$estimate_type == "ame", ]
    list(ame = out$estimate, msg = msg)
  }
  ref <- heard(marginaleffects::set_modeldata(local_fit(y ~ x + z), adc_data()))
  expect_length(ref$msg, 0L)
  expect_length(ref$ame, 2L)
  # marginaleffects gives its own notice once per session.
  withr::local_options(marginaleffects_safe = TRUE)
  fits <- list(
    local_fit(y ~ x + z),
    local_fit(y ~ x + z),
    local_fit(yb ~ x + z, stats::glm, family = stats::binomial()),
    local_fit(y ~ x + z + (1 | id), lme4::lmer)
  )
  for (fit in fits) {
    res <- heard(fit)
    expect_length(res$msg, 1L)
    expect_match(res$msg, text, fixed = TRUE)
    expect_match(res$msg, "set_modeldata(model, data)", fixed = TRUE)
    expect_false(anyNA(res$ame))
  }
  expect_equal(heard(fits[[1L]])$ame, ref$ame, tolerance = 1e-10)
  # The closed-form contrasts of an lm under a cluster-robust variance.
  res <- heard(fits[[1L]], vcov = "CR2", cluster = adc_data()$id)
  expect_length(res$msg, 1L)
  expect_match(res$msg, text, fixed = TRUE)
  # Two models: one warning, which names those it concerns.
  res <- heard(list(fits[[1L]], lm(y ~ x, data = adc_data()), fits[[3L]]))
  expect_length(res$msg, 1L)
  expect_match(res$msg, "The AME for Model 1, Model 3 are", fixed = TRUE)
  # No AME, no such warning.
  expect_no_warning(table_regression(fits[[1L]], show_columns = "b"))
})

test_that("a glmmTMB formula with a vector of thresholds keeps its other AME", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("glmmTMB")
  d <- adc_data()
  k <- c(-9, -0.5, 0.5, 9)
  named <- list(
    glmmTMB::glmmTMB(y ~ I(x > k[3]) + w + (1 | id), data = d),
    glmmTMB::glmmTMB(yb ~ cut(x, k) + w + (1 | id), data = d, family = binomial)
  )
  literal <- list(
    glmmTMB::glmmTMB(y ~ I(x > 0.5) + w + (1 | id), data = d),
    glmmTMB::glmmTMB(
      yb ~ cut(x, c(-9, -0.5, 0.5, 9)) + w + (1 | id),
      data = d,
      family = binomial
    )
  )
  for (i in seq_along(named)) {
    tmb <- named[[i]]$obj$env
    last <- tmb$last.par
    run <- adc_run(named[[i]])
    # The fit is left as it was: predictions read these parameters.
    expect_equal(tmb$last.par, last)
    expect_true("spicy_undefined_stat" %in% run$warnings)
    expect_false("spicy_fallback" %in% run$warnings)
    expect_gt(length(run$ame), 0L)
    w <- function(ame) ame[startsWith(names(ame), "w")]
    expect_length(w(run$ame), 1L)
    expect_equal(w(run$ame), w(adc_run(literal[[i]])$ame), tolerance = 1e-7)
  }
})

test_that("a predictor whose coefficient is aliased says why its AME is empty", {
  skip_on_cran()
  skip_if_no_adc()
  d <- adc_data()
  cols <- c("b", "ame")
  fits <- list(
    lm(y ~ I(w * 2) + w + x, data = d),
    glm(yb ~ scale(w) + w + x, data = d, family = binomial)
  )
  for (fit in fits) {
    expect_warning(
      out <- table_regression(fit, show_columns = cols, output = "long"),
      "No AME for `w` in the model: the coefficient is not estimated.",
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    ame <- out[out$estimate_type %in% "ame", ]
    expect_true("x" %in% ame$term)
    expect_false(any(is.finite(ame$estimate[ame$term == "w"])))
    expect_no_warning(table_regression(fit, show_columns = "b"))
  }
  # The variable keeps its AME when the aliased term is the other one, and
  # a predictor held by no other term has nothing to explain.
  expect_no_warning(
    table_regression(lm(y ~ w + I(w * 2) + x, data = d), show_columns = cols)
  )
  d$w2 <- d$w * 2
  expect_no_warning(
    table_regression(lm(y ~ w2 + w + x, data = d), show_columns = cols)
  )
})

test_that("a model without a predictor says so in the place of its AME", {
  skip_on_cran()
  skip_if_no_adc()
  for (pkg in c("MASS", "lme4", "betareg", "survival")) {
    skip_if_not_installed(pkg)
  }
  d <- adc_data()
  d$p <- stats::plogis(d$y)
  d$u <- d$y + stats::rnorm(20)[as.integer(d$id)] * d$x
  expect_reason <- function(fit, why, ...) {
    said <- character()
    out <- withCallingHandlers(
      table_regression(fit, show_columns = c("b", "ame"), output = "long", ...),
      warning = function(w) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    )
    expect_false("ame" %in% out$estimate_type)
    expect_length(said, 1L)
    expect_match(said, paste0("not computed: ", why, ".\n"), fixed = TRUE)
  }
  none <- "the model has no predictor of its outcome"
  fit <- glm(yb ~ 1, data = d, family = binomial)
  expect_reason(fit, none)
  expect_reason(fit, none, vcov = "HC3")
  expect_reason(lm(y ~ 1, data = d), none)
  expect_reason(MASS::polr(ord ~ 1, data = d, Hess = TRUE), none)
  # A variable without an effect on the outcome: an offset, a stratum, a
  # predictor of the precision.
  expect_reason(glm(cnt ~ offset(log(e)), data = d, family = poisson), none)
  strata <- survival::strata
  expect_reason(survival::survreg(survival::Surv(e) ~ strata(g), d), none)
  expect_reason(betareg::betareg(p ~ 1 | x, data = d), none)
  expect_reason(lme4::lmer(y ~ 1 + (1 | id), data = d), none)
  # A random slope alone.
  expect_reason(
    lme4::lmer(u ~ 1 + (0 + x | id), data = d),
    "the model has no predictor with a fixed effect on its outcome"
  )
  # The covariance over the visits is no random effect.
  skip_if_not_installed("mmrm")
  d$visit <- factor(rep(1:10, each = 20))
  expect_reason(mmrm::mmrm(y ~ 1 + cs(visit | id), data = d), none)
})

test_that("a formula with `$` whose data are gone gets one warning", {
  skip_on_cran()
  skip_if_no_adc()
  gone <- adc_data()
  fit <- lm(y ~ gone$x + z, data = gone)
  rm(gone)
  classes <- character()
  withCallingHandlers(
    table_regression(fit, show_columns = c("b", "ame")),
    warning = function(w) {
      classes <<- c(classes, class(w)[[1L]])
      invokeRestart("muffleWarning")
    }
  )
  expect_identical(classes, "spicy_fallback")
})

test_that("a dynlm fitted on series reads its rows by position", {
  skip_on_cran()
  skip_if_no_adc()
  L <- function(x, k) c(rep(NA, k), x[seq_len(length(x) - k)])
  season <- function(x) factor(rep(1:4, length.out = length(x)))
  u <- cumsum(sin(1:60))
  v <- cos(1:60 * 1.7)
  # dynlm() names the rows after the dates of a quarterly series.
  as_dynlm <- function(fit) {
    rownames(fit$model) <- as.character(seq(1, by = 0.25, length.out = 60))
    names(fit$fitted.values) <- rownames(fit$model)
    class(fit) <- c("dynlm", "lm")
    fit
  }
  run <- adc_run(as_dynlm(lm(u ~ L(v, 0))))
  expect_length(run$warnings, 0L)
  expect_equal(unname(run$ame), coef(lm(u ~ v))[["v"]], tolerance = 1e-6)
  expect_warning(
    out <- table_regression(
      as_dynlm(lm(u ~ v + season(u))),
      show_columns = c("b", "ame"),
      output = "long"
    ),
    "depend on the place of each row in the series",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true("v" %in% out$term)
  expect_false(any(out$estimate_type == "ame" & is.finite(out$estimate)))
})

test_that("the AME of a Bayesian fit is taken on the data the fit stores", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("marginaleffects", "1.0.0")
  # The parts of an rstanarm fit the function reads.
  as_stan <- function(fit, data) {
    fit$data <- data
    class(fit) <- c("stanreg", "glm", "lm")
    fit
  }
  d <- adc_data()
  d$y[3] <- NA
  own <- d
  fit <- as_stan(glm(y ~ log(z) + w, data = d), d)
  d$z <- d$z + 50
  held <- attr(.bayes_on_own_data(fit), "marginaleffects_modeldata")
  expect_equal(held$z, own$z[-3L])
  # A variable outside the stored data, or no data: left as it came.
  z2 <- own$z
  out <- as_stan(glm(y ~ z2 + w, data = own), own)
  expect_null(attr(.bayes_on_own_data(out), "marginaleffects_modeldata"))
  out <- as_stan(glm(y ~ log(z) + w, data = own), environment())
  expect_null(attr(.bayes_on_own_data(out), "marginaleffects_modeldata"))
})

test_that("a Bayesian fit whose data were replaced keeps its AME", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("marginaleffects", "1.0.0")
  skip_if_not_installed("rstanarm")
  skip_if_not_installed("collapse")
  .skip_unless_local_stan()
  d <- adc_data(60)
  suppressWarnings(capture.output(
    fit <- rstanarm::stan_glm(
      y ~ log(z) + w,
      data = d,
      chains = 1,
      iter = 300,
      seed = 1,
      refresh = 0
    )
  ))
  before <- adc_run(fit)$ame
  expect_length(before, 2L)
  d$z <- d$z + 50
  expect_equal(adc_run(fit)$ame, before, tolerance = 1e-10)
})

test_that("a gam finds its data where the table is called", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("mgcv")
  s <- mgcv::s
  d <- adc_data()
  local_run <- function(make) {
    d_in <- adc_data()
    d_in$m <- cbind(d_in$x, d_in$z)
    fit <- make(d_in)
    c(adc_run(fit), list(b_x = coef(fit)[["I(x^2)"]]))
  }
  # I(x^2) and C(g, contr.sum) do not give x and g back from a model frame.
  for (fitter in list(mgcv::gam, mgcv::bam)) {
    r <- local_run(function(d_in) {
      fitter(y ~ s(z) + I(x^2) + C(g, contr.sum), data = d_in)
    })
    expect_length(r$warnings, 0L)
    expect_equal(r$ame[["I(x^2) NA"]], 2 * r$b_x * mean(d$x), tolerance = 1e-5)
    # Two levels of g, x and z.
    expect_equal(sum(is.finite(r$ame)), 4L)
  }
  # A column of the data can be a matrix. Its smooth has no AME: that is the
  # only warning.
  r <- local_run(function(d_in) {
    mgcv::gam(y ~ s(m) + I(x^2) + C(g, contr.sum), data = d_in)
  })
  expect_identical(sum(r$warnings == "warning"), 1L)
  expect_true("spicy_undefined_stat" %in% r$warnings)
  expect_equal(sum(is.finite(r$ame)), 3L)
  # An `offset =` argument, which predict() of mgcv leaves out: the same
  # model by glm(), its offset in the formula.
  arg <- local_run(function(d_in) {
    mgcv::gam(cnt ~ I(x^2) + g, poisson, data = d_in, offset = log(e))
  })
  twin <- glm(cnt ~ I(x^2) + g + offset(log(e)), family = poisson, data = d)
  expect_length(arg$warnings, 0L)
  expect_equal(arg$ame, adc_run(twin)$ame, tolerance = 1e-5)
  # Out of the function, the data are gone: the model frame does for x, not
  # for what it does not give back, and the warning says what to do.
  held <- (function() {
    d_in <- adc_data()
    list(
      mgcv::gam(y ~ x + z, data = d_in),
      mgcv::gam(y ~ x + C(g, contr.sum), data = d_in)
    )
  })()
  r <- adc_run(held[[1L]])
  expect_match(adc_message(held[[1L]]), "computed on the model frame")
  expect_equal(r$ame[["x NA"]], coef(held[[1L]])[["x"]], tolerance = 1e-6)
  expect_match(
    adc_message(held[[2L]]),
    "Build the table in the function that fits the model",
    fixed = TRUE
  )
})

test_that("a fixest fit whose fixed effects are iterated keeps its AME", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("fixest")
  d <- adc_data(240)
  d$visit <- factor(rep(1:3, each = 80))
  d$t <- rep(1:30, each = 8)
  d$iv <- d$x + withr::with_seed(1, stats::rnorm(240))
  d$s <- as.numeric(d$visit) + d$iv
  # Three sets of fixed effects, two with a varying slope: fixest solves them
  # by iteration, in the fit and again in predict(), to the precision of that
  # iteration only. The predictions are compared without them.
  fit <- fixest::feols(y ~ x * z | visit[iv] + id[s] + t, d, notes = FALSE)
  expect_null(.ame_data_check(fit, d))
  expect_false(.fixest_data_changed(fit))
  expect_ame_kept(fit)
  # Other data than those of the fit, which are intact.
  expect_equal(.ame_data_check(fit, transform(d, x = x + 1)), .AME_NO_MATCH)
  # A value that changed after the fit is still seen.
  b <- adc_run(fit)$b
  d$x[5L] <- d$x[5L] + 0.5
  expect_ame_refused(adc_run(fit), b)
})

test_that("a gam is not averaged over another object of the same name", {
  skip_on_cran()
  skip_if_no_adc()
  skip_if_not_installed("mgcv")
  d <- adc_data()
  # The workspace has a `dd` with the rows of the one the model is fitted
  # on, in a function. A function of the formula alone reads the `x` that
  # differs. The columns of poly() are the same for both, not its predictions.
  withr::defer(rm(list = "dd", envir = globalenv()))
  shifted <- transform(d, x = x + 1)
  assign("dd", shifted, envir = globalenv())
  for (f in c(cnt ~ I(x^2) + g, cnt ~ poly(x, 2) + g)) {
    run <- function(dd) adc_run(mgcv::gam(f, poisson, data = dd))
    twin <- function(d) {
      environment(f) <- environment()
      adc_run(glm(f, poisson, data = d))$ame
    }
    got <- run(d)
    expect_length(got$warnings, 0L)
    expect_equal(got$ame, twin(d), tolerance = 1e-5)
    # The data of the workspace, when they are those of the fit.
    expect_equal(run(shifted)$ame, twin(shifted), tolerance = 1e-5)
  }
  # The offset alone reads what differs.
  assign("dd", transform(d, e = rev(e)), envir = globalenv())
  got <- (function(dd) {
    adc_run(mgcv::gam(cnt ~ I(x^2) + g, poisson, data = dd, offset = log(e)))
  })(d)
  f <- cnt ~ I(x^2) + g + offset(log(e))
  expect_length(got$warnings, 0L)
  expect_equal(
    got$ame,
    adc_run(glm(f, poisson, data = d))$ame,
    tolerance = 1e-5
  )
})
