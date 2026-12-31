# ---------------------------------------------------------------------------
# Phase 5b tests: as_regression_frame() method for nnet::multinom.
#
# Coverage:
#   * 3-class multinomial with numeric predictors -- per-outcome blocks
#     of coefs, outcome_level populated, reference outcome stashed.
#   * 3-class multinomial with factor predictor -- per-outcome ref rows
#     for the factor (one ref row per outcome × factor).
#   * Schema validity in all paths.
#   * Oracle cross-validation against parameters::model_parameters().
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.fit_multinom_iris <- function() {
  skip_if_not_installed("nnet")
  nnet::multinom(
    Species ~ Sepal.Length + Sepal.Width,
    data = iris,
    trace = FALSE
  )
}

# The species overlap on this measure. On both sepal measures setosa is apart,
# so that nnet drops a direction of the information from its standard errors.
.fit_multinom_length <- function() {
  skip_if_not_installed("nnet")
  nnet::multinom(Species ~ Sepal.Length, data = iris, trace = FALSE)
}

.fit_multinom_factor <- function() {
  skip_if_not_installed("nnet")
  d <- iris
  d$big <- factor(ifelse(d$Petal.Width > 1, "big", "small"))
  nnet::multinom(Species ~ Sepal.Length + big, data = d, trace = FALSE)
}


# ---- 1. Schema validity + core fields ------------------------------------

test_that("as_regression_frame.multinom produces a schema-valid frame", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
})

test_that("multinom: required attributes are attached", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(attr(fr, "spicy_frame_version"), spicy_frame_version())
  expect_identical(attr(fr, "fit"), fit)
})

test_that("multinom: info$class is 'multinom'", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$class, "multinom")
})

test_that("multinom: info$family is multinomial/logit", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$family$family, "multinomial")
  expect_identical(fr$info$family$link, "logit")
})

test_that("multinom: info$dv reads the response variable name", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$dv, "Species")
})

test_that("multinom: n_obs uses nrow(fitted.values), NOT summary()$n", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$n_obs, as.integer(nrow(fit$fitted.values)))
  # Sanity: the iris fixture has 150 rows.
  expect_identical(fr$info$n_obs, 150L)
})


# ---- 2. Reference outcome + response levels ------------------------------

test_that("multinom: reference outcome = fit$lev[1L]", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$reference_outcome, fit$lev[1L])
  expect_identical(fr$info$extras$reference_outcome, "setosa")
})

test_that("multinom: response_levels matches fit$lev", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$extras$response_levels, fit$lev)
})


# ---- 3. Per-outcome coef blocks ------------------------------------------

test_that("multinom: coefs table has (n_outcomes - 1) blocks of (n_preds + 1) rows", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  # 3 outcomes -> 2 non-ref blocks; 2 predictors + Intercept = 3 rows per block
  non_ref_rows <- fr$coefs[!fr$coefs$is_ref, ]
  expect_identical(nrow(non_ref_rows), 6L)
  expect_setequal(
    unique(non_ref_rows$outcome_level),
    c("versicolor", "virginica")
  )
})

test_that("multinom: outcome_level populated on EVERY coefs row", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_false(any(is.na(fr$coefs$outcome_level)))
})

test_that("multinom: each outcome block includes (Intercept) + predictors", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  # Phase 7c4: term is prefixed with the outcome ("versicolor: (Intercept)")
  # to keep each row uniquely identifiable through the body builder's
  # per-model term-pivot.
  for (out in c("versicolor", "virginica")) {
    block <- fr$coefs[fr$coefs$outcome_level == out & !fr$coefs$is_ref, ]
    expect_true(paste0(out, ": (Intercept)") %in% block$term, info = out)
    expect_true(paste0(out, ": Sepal.Length") %in% block$term, info = out)
    expect_true(paste0(out, ": Sepal.Width") %in% block$term, info = out)
  }
})


# ---- 4. Coef extraction matches coef + SE matrices -----------------------

test_that("multinom: coefs estimates match stats::coef(fit) matrix entries", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  cm <- stats::coef(fit)
  for (out in rownames(cm)) {
    for (term in colnames(cm)) {
      # Phase 7c4: term is prefixed with the outcome.
      prefixed_term <- paste0(out, ": ", term)
      row <- fr$coefs[
        fr$coefs$outcome_level == out &
          fr$coefs$term == prefixed_term &
          !fr$coefs$is_ref,
      ]
      expect_equal(
        row$estimate,
        unname(cm[out, term]),
        tolerance = 1e-10,
        info = paste(out, "::", term)
      )
    }
  }
})

test_that("multinom: SE matches summary(fit)$standard.errors matrix entries", {
  fit <- .fit_multinom_length()
  fr <- as_regression_frame(fit, model_id = "M1")
  sm <- summary(fit)$standard.errors
  for (out in rownames(sm)) {
    for (term in colnames(sm)) {
      prefixed_term <- paste0(out, ": ", term)
      row <- fr$coefs[
        fr$coefs$outcome_level == out &
          fr$coefs$term == prefixed_term &
          !fr$coefs$is_ref,
      ]
      expect_equal(
        row$std_error,
        unname(sm[out, term]),
        tolerance = 1e-8,
        info = paste(out, "::", term)
      )
    }
  }
})

test_that("the standard errors of a category apart are not cut short", {
  skip_on_cran()
  # nnet gives 9 for the slopes of the length, where the information has 71.
  fit <- .fit_multinom_iris()
  X <- stats::model.matrix(fit)
  p <- stats::fitted(fit)[, -1L]
  block <- function(i, j) crossprod(X, X * p[, i] * ((i == j) - p[, j]))
  info <- rbind(
    cbind(block(1, 1), block(1, 2)),
    cbind(block(2, 1), block(2, 2))
  )
  fr <- as_regression_frame(fit, model_id = "M1")
  by_hand <- sqrt(diag(solve(info)))
  expect_length(by_hand, 6L)
  expect_equal(fr$coefs$std_error, unname(by_hand), tolerance = 1e-5)
})


# ---- 5. Inference --------------------------------------------------------

test_that("multinom: Wald z asymptotic (test_type='z', df=Inf, ci_method='wald')", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(fr$info$ci_method, "wald")
  non_ref <- fr$coefs[!fr$coefs$is_ref, ]
  expect_true(all(non_ref$test_type == "z"))
  expect_true(all(is.infinite(non_ref$df)))
})

test_that("multinom: p-values computed as 2 * pnorm(-abs(z))", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  non_ref <- fr$coefs[!fr$coefs$is_ref, ]
  expected_p <- 2 * stats::pnorm(-abs(non_ref$statistic))
  expect_equal(non_ref$p_value, expected_p, tolerance = 1e-12)
})


# ---- 6. Factor predictor: per-outcome reference rows ---------------------

test_that("multinom: each outcome block gets its own factor reference row", {
  fit <- .fit_multinom_factor()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_invisible(spicy:::validate_regression_frame(fr))
  # `big` factor (2 levels) -> 1 ref row per outcome x 2 outcomes = 2 ref rows
  ref_rows <- fr$coefs[fr$coefs$is_ref, ]
  expect_identical(nrow(ref_rows), 2L)
  expect_setequal(ref_rows$outcome_level, c("versicolor", "virginica"))
  expect_true(all(ref_rows$parent_var == "big"))
})


# ---- 7. Supports + title -------------------------------------------------

test_that("multinom: supports$exponentiate = TRUE (RR vs reference outcome)", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_true(fr$info$supports$exponentiate)
})

test_that("multinom: title_prefix = 'Multinomial logistic regression'", {
  fit <- .fit_multinom_iris()
  fr <- as_regression_frame(fit, model_id = "M1")
  expect_identical(
    fr$info$extras$title_prefix,
    "Multinomial logistic regression"
  )
})


# ---- 8. Oracle: parameters::model_parameters() ---------------------------

test_that("multinom coefs match parameters::model_parameters() (oracle)", {
  skip_if_not_installed("parameters")
  fit <- .fit_multinom_length()
  fr <- as_regression_frame(fit, model_id = "M1")

  oracle <- parameters::model_parameters(fit, ci = 0.95, exponentiate = FALSE)

  non_ref <- fr$coefs[!fr$coefs$is_ref, ]
  n_checked <- 0L
  for (i in seq_len(nrow(non_ref))) {
    spicy_row <- non_ref[i, ]
    # parameters reports per-outcome coefs; match on (Parameter, Response).
    # Phase 7c4: spicy's term is "<outcome>: <predictor>"; strip the
    # prefix to compare against parameters' bare Parameter column.
    bare_term <- sub(
      paste0("^", spicy_row$outcome_level, ": "),
      "",
      spicy_row$term
    )
    oracle_row <- oracle[
      oracle$Parameter == bare_term &
        oracle$Response == spicy_row$outcome_level,
    ]
    if (nrow(oracle_row) == 0L) {
      next
    }
    expect_equal(
      spicy_row$estimate,
      oracle_row$Coefficient,
      tolerance = 1e-6,
      info = paste(spicy_row$outcome_level, "::", spicy_row$term)
    )
    expect_equal(
      spicy_row$std_error,
      oracle_row$SE,
      tolerance = 1e-6,
      info = paste(spicy_row$outcome_level, "::", spicy_row$term)
    )
    expect_lt(abs(spicy_row$p_value - oracle_row$p), 1e-8)
    n_checked <- n_checked + 1L
  }
  expect_oracle_covered(n_checked, nrow(non_ref))
})

test_that("the row of another model follows the categories of its term", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  set.seed(8)
  d <- data.frame(
    x = rnorm(300),
    w = rnorm(300),
    g = factor(sample(c("a", "b", "c"), 300, TRUE)),
    y = factor(sample(c("t", "u", "v"), 300, TRUE)),
    b = rbinom(300, 1, 0.5)
  )
  mm <- nnet::multinom(y ~ x * g, data = d, trace = FALSE)
  gl <- glm(b ~ x * g, binomial, data = d)
  li <- lm(w ~ x * g, data = d)
  terms_of <- function(models, ...) {
    tab <- table_regression(models, show_columns = "b", ...)
    rows <- trimws(tab$Variable)
    rows[!rows %in% c("n", "AIC") & !grepl("R\u00b2", rows)]
  }
  grouped <- c(
    c("(Intercept):", "u", "v", "(Intercept)"),
    c("x:", "u", "v", "x"),
    c("g:", "u: a (ref.)", "v: a (ref.)", "u: b", "v: b", "u: c", "v: c"),
    c("a (ref.)", "b", "c"),
    c("x \u00d7 b:", "u", "v", "x \u00d7 c:", "u", "v"),
    c("x \u00d7 g:", "x \u00d7 b", "x \u00d7 c")
  )
  expect_identical(terms_of(list(mm, gl)), grouped)
  expect_identical(terms_of(list(mm, gl, li)), grouped)
  flat <- c(
    c("u: (Intercept)", "v: (Intercept)", "(Intercept)", "u: x", "v: x", "x"),
    c("u: ga (ref.)", "v: ga (ref.)", "u: gb", "v: gb", "u: gc", "v: gc"),
    c("ga (ref.)", "gb", "gc"),
    c("u: x \u00d7 gb", "v: x \u00d7 gb", "u: x \u00d7 gc", "v: x \u00d7 gc"),
    c("x \u00d7 gb", "x \u00d7 gc")
  )
  expect_identical(terms_of(list(mm, gl), factor_layout = "flat"), flat)
  # The other model first: its row, then the categories.
  expect_identical(
    terms_of(list(gl, mm))[1:8],
    c("(Intercept)", "(Intercept):", "u", "v", "x", "x:", "u", "v")
  )
  # Every constant goes last.
  last <- terms_of(list(mm, gl), intercept_position = "last")
  expect_identical(last, c(grouped[-(1:4)], grouped[1:4]))
  # The rows of the machine output are in the same order.
  long <- as.data.frame(table_regression(
    list(mm, gl),
    show_columns = "b",
    output = "long"
  ))
  expect_identical(
    unique(long$term)[1:6],
    c("u: (Intercept)", "v: (Intercept)", "(Intercept)", "u: x", "v: x", "x")
  )
})

test_that("a warning the model frame gives at each rebuild is said once", {
  # A multinom and a svyolr keep no model frame: their table rebuilds it for
  # the design, the variance, and the notes.
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("survey")
  skip_if_not_installed("marginaleffects")
  d <- withr::with_seed(3, {
    x <- rnorm(200)
    data.frame(
      y = cut(
        x + rlogis(200),
        c(-Inf, -1, 1, Inf),
        labels = c("low", "mid", "high"),
        ordered_result = TRUE
      ),
      x = c("n/a", format(x[-1]))
    )
  })
  design <- survey::svydesign(~1, weights = ~1, data = d)
  fits <- suppressWarnings(list(
    nnet::multinom(y ~ as.numeric(x), d, trace = FALSE),
    nnet::multinom(y ~ as.numeric(x), d, trace = FALSE, Hess = TRUE),
    survey::svyolr(y ~ as.numeric(x), design)
  ))
  said <- function(...) {
    n <- 0L
    withCallingHandlers(table_regression(...), warning = function(w) {
      n <<- n + grepl("NAs introduced by coercion", conditionMessage(w))
      invokeRestart("muffleWarning")
    })
    n
  }
  for (fit in fits) {
    expect_identical(said(fit), 1L)
    expect_identical(said(fit, show_columns = c("b", "ame")), 1L)
    expect_identical(said(list(A = fit, B = fit)), 1L)
  }
})
