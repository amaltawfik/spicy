# ---------------------------------------------------------------------------
# as_regression_frame() methods for robustbase::lmrob() and glmrob().
#
# The oracles are robustbase's own documented examples (?lmrob, ?glmrob),
# reproduced with set.seed(0) as those examples do: the S step of lmrob()
# draws random subsamples. dev/_source/2026-12-17/specs/robustbase.md,
# section 6, records the values and how they were read.
# ---------------------------------------------------------------------------

# ---- Fixtures -------------------------------------------------------------

.rb_data <- function(name) {
  e <- new.env()
  utils::data(list = name, package = "robustbase", envir = e)
  e[[name]]
}

.rb_lmrob <- function(formula, data, ...) {
  set.seed(0)
  robustbase::lmrob(formula, data = data, ...)
}

.rb_coleman <- function(...) .rb_lmrob(Y ~ ., .rb_data("coleman"), ...)

.rb_carrots <- function() {
  robustbase::glmrob(
    cbind(success, total - success) ~ logdose + block,
    family = binomial,
    data = .rb_data("carrots"),
    method = "Mqle",
    control = robustbase::glmrobMqle.control(tcc = 1.2)
  )
}

.rb_epilepsy <- function() {
  robustbase::glmrob(
    Ysum ~ Age10 + Base4 * Trt,
    family = poisson,
    data = .rb_data("epilepsy"),
    method = "Mqle",
    control = robustbase::glmrobMqle.control(tcc = 1.2)
  )
}

.rb_vaso <- function() {
  robustbase::glmrob(
    Y ~ log(Volume) + log(Rate),
    family = binomial,
    data = .rb_data("vaso"),
    method = "BY"
  )
}

.rb_b <- function(fr) {
  fr$coefs[fr$coefs$estimate_type == "B" & !fr$coefs$is_ref, ]
}

.rb_row <- function(fr, term) {
  b <- .rb_b(fr)
  b[b$term == term, ]
}

.rb_render <- function(tab) paste(capture.output(print(tab)), collapse = "\n")


# ---- 1. The frame reads summary() ----------------------------------------

test_that("an lmrob frame is schema-valid and reads summary() row by row", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  for (fit in list(.rb_coleman(), .rb_coleman(setting = "KS2014"))) {
    fr <- as_regression_frame(fit)
    expect_invisible(validate_regression_frame(fr))
    sm <- summary(fit)$coefficients
    b <- .rb_b(fr)
    expect_equal(b$estimate, unname(sm[b$term, 1]), tolerance = 1e-12)
    expect_equal(b$std_error, unname(sm[b$term, 2]), tolerance = 1e-12)
    expect_equal(b$p_value, unname(sm[b$term, 4]), tolerance = 1e-12)
    expect_true(all(b$test_type == "t"))
    expect_true(all(b$df == fit$df.residual))
    crit <- stats::qt(0.975, fit$df.residual)
    expect_equal(
      b$ci_lower,
      b$estimate - crit * b$std_error,
      tolerance = 1e-12
    )
  }
})

test_that("a glmrob frame tests on z, as summary() does", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  fit <- .rb_carrots()
  fr <- as_regression_frame(fit)
  expect_invisible(validate_regression_frame(fr))
  sm <- summary(fit)$coefficients
  b <- .rb_b(fr)
  expect_equal(b$estimate, unname(sm[b$term, 1]), tolerance = 1e-12)
  expect_equal(b$std_error, unname(sm[b$term, 2]), tolerance = 1e-12)
  expect_equal(b$p_value, unname(sm[b$term, 4]), tolerance = 1e-12)
  expect_true(all(b$test_type == "z"))
  expect_true(all(is.infinite(b$df)))
  expect_identical(fr$info$class, "glmrob")
})


# ---- 2. Oracles (?lmrob and ?glmrob examples, set.seed(0)) ----------------

test_that("O1: coleman, default MM-estimator", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # ?lmrob example, set.seed(0); values executed with robustbase 0.99-7
  # (specs/robustbase.md, O1).
  fr <- as_regression_frame(.rb_coleman())
  i <- .rb_row(fr, "(Intercept)")
  expect_equal(i$estimate, 30.50231995, tolerance = 1e-8)
  expect_equal(i$std_error, 6.71260384, tolerance = 1e-8)
  expect_equal(i$p_value, 4.58891e-04, tolerance = 1e-5)
  s <- .rb_row(fr, "salaryP")
  expect_equal(s$estimate, -1.66614686, tolerance = 1e-8)
  expect_equal(s$std_error, 0.43128710, tolerance = 1e-8)
  st <- fr$info$fit_stats
  expect_equal(st$sigma, 1.133835489, tolerance = 1e-8)
  expect_equal(st$r2_robust, 0.9813841267, tolerance = 1e-9)
  expect_equal(st$adj_r2_robust, 0.9747356005, tolerance = 1e-9)
  expect_identical(st$n_outliers, 1L)
  expect_identical(
    fr$info$extras$title_prefix,
    "Robust linear regression (MM-estimator)"
  )
})

test_that("O2: coleman, KS2014 setting (Koller-Stahel variance, LQQ psi)", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # ?lmrob example, setting = "KS2014", set.seed(0) (specs O2).
  fit <- .rb_coleman(setting = "KS2014")
  fr <- as_regression_frame(fit)
  i <- .rb_row(fr, "(Intercept)")
  expect_equal(i$estimate, 30.43634502, tolerance = 1e-8)
  expect_equal(i$std_error, 6.07018085, tolerance = 1e-8)
  s <- .rb_row(fr, "salaryP")
  expect_equal(s$estimate, -1.67840048, tolerance = 1e-8)
  expect_equal(s$std_error, 0.51386511, tolerance = 1e-8)
  expect_equal(fr$info$fit_stats$sigma, 0.9745701, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$r2_robust, 0.9819577, tolerance = 1e-6)
  expect_identical(fr$info$extras$robust_estimator$psi, "lqq")
  expect_identical(
    fr$info$vcov_label,
    spicy_str("note_vcov_classical_mm_ks")
  )
})

test_that("O3-O5: starsCYG, stackloss and delivery", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # starsCYG: ?lmrob example ("slope ~= 2.2", four outliers) (specs O3).
  fr <- as_regression_frame(
    .rb_lmrob(log.light ~ log.Te, .rb_data("starsCYG"))
  )
  expect_equal(.rb_row(fr, "log.Te")$estimate, 2.253161348, tolerance = 1e-6)
  expect_equal(.rb_row(fr, "log.Te")$std_error, 0.7690607, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$r2_robust, 0.3737352, tolerance = 1e-6)
  expect_identical(fr$info$fit_stats$n_outliers, 4L)
  # stackloss (specs O4).
  fr <- as_regression_frame(.rb_lmrob(stack.loss ~ ., stackloss))
  expect_equal(.rb_row(fr, "Air.Flow")$estimate, 0.9388453, tolerance = 1e-6)
  expect_equal(.rb_row(fr, "Air.Flow")$std_error, 0.11742919, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$sigma, 1.912355, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$r2_robust, 0.9592785, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$adj_r2_robust, 0.9520924, tolerance = 1e-6)
  expect_identical(fr$info$fit_stats$n_outliers, 1L)
  # delivery (specs O5).
  fr <- as_regression_frame(
    .rb_lmrob(delTime ~ n.prod + distance, .rb_data("delivery"))
  )
  expect_equal(.rb_row(fr, "n.prod")$estimate, 1.47178904, tolerance = 1e-6)
  expect_equal(.rb_row(fr, "n.prod")$std_error, 0.14010501, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$sigma, 2.023406, tolerance = 1e-6)
  expect_equal(fr$info$fit_stats$r2_robust, 0.9494281, tolerance = 1e-6)
  expect_identical(fr$info$fit_stats$n_outliers, 1L)
})

test_that("O7: carrots, Mqle binomial with tcc = 1.2", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # ?glmrob example (Rfit1) (specs O7).
  fit <- .rb_carrots()
  fr <- as_regression_frame(fit)
  r <- .rb_row(fr, "logdose")
  expect_equal(r$estimate, -2.0491077947, tolerance = 1e-9)
  expect_equal(r$std_error, 0.3684762667, tolerance = 1e-9)
  expect_equal(r$statistic, -5.5610306, tolerance = 1e-7)
  expect_identical(fr$info$extras$title_prefix, "Robust logistic regression")
  expect_equal(fr$info$extras$robust_estimator$tuning, 1.2)
  # The odds ratios are exp() of the coefficients.
  tab <- table_regression(fit, exponentiate = TRUE)
  td <- broom::tidy(tab)
  expect_equal(
    td$estimate[td$term == "logdose"],
    exp(-2.0491077947),
    tolerance = 1e-8
  )
})

test_that("O8: epilepsy, Mqle Poisson, and its AME", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("marginaleffects")
  # ?glmrob example (specs O8). AME of Age10 = mean(mu) * b, computed by
  # hand from predict(fit, type = "response"): 4.438455.
  fit <- .rb_epilepsy()
  fr <- as_regression_frame(fit, show_columns = c("b", "se", "p", "ame"))
  r <- .rb_row(fr, "Age10")
  expect_equal(r$estimate, 0.15843380160, tolerance = 1e-8)
  expect_equal(r$std_error, 0.047444048, tolerance = 1e-8)
  ame <- fr$coefs[fr$coefs$estimate_type == "ame" & fr$coefs$term == "Age10", ]
  expect_equal(ame$estimate, 4.438455, tolerance = 1e-6)
  expect_equal(
    ame$estimate,
    mean(stats::predict(fit, type = "response")) * stats::coef(fit)[["Age10"]],
    tolerance = 1e-8
  )
})

test_that("O9: vaso, Bianco-Yohai; its AME is refused", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # ?glmrob example (specs O9).
  fit <- .rb_vaso()
  fr <- as_regression_frame(fit)
  r <- .rb_row(fr, "log(Volume)")
  expect_equal(r$estimate, 10.734324514, tolerance = 1e-8)
  expect_equal(r$std_error, 15.29477537, tolerance = 1e-8)
  expect_identical(fr$info$family$family, "binomial")
  expect_identical(fr$info$vcov_label, spicy_str("note_vcov_classical_by"))
  expect_error(
    table_regression(fit, show_columns = c("b", "ame")),
    "method = \"BY\"",
    class = "spicy_unsupported"
  )
})


# ---- 3. Titles, estimator note and fit statistics -------------------------

test_that("the S-estimator is titled as such and states no efficiency", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  fr <- as_regression_frame(.rb_coleman(method = "S"))
  expect_identical(
    fr$info$extras$title_prefix,
    "Robust linear regression (S-estimator)"
  )
  expect_true(is.na(fr$info$extras$robust_estimator$efficiency))
  expect_equal(fr$info$extras$robust_estimator$breakdown, 0.5)
  expect_identical(fr$info$vcov_label, spicy_str("note_vcov_classical_s"))
  expect_identical(
    .lmrob_title_prefix("M"),
    "Robust linear regression (M-estimator)"
  )
})

test_that("a non-default tuning constant states no efficiency", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  fr <- as_regression_frame(.rb_coleman(tuning.psi = 3.5))
  expect_true(is.na(fr$info$extras$robust_estimator$efficiency))
})

test_that("the note names the estimator, in English and in French", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  withr::local_options(spicy.language = "en")
  out <- .rb_render(table_regression(.rb_coleman()))
  expect_match(out, "Robust linear regression (MM-estimator)", fixed = TRUE)
  expect_match(
    out,
    "Estimator: bisquare psi, 95% efficiency, 50% breakdown point.",
    fixed = TRUE
  )
  expect_match(out, "classical (MM-estimation, asymptotic)", fixed = TRUE)
  out <- .rb_render(table_regression(.rb_carrots()))
  expect_match(out, "Huber psi", fixed = TRUE)
  expect_match(out, "tuning constant 1.2", fixed = TRUE)
  expect_match(out, "robust quasi-likelihood", fixed = TRUE)

  withr::local_options(spicy.language = "fr")
  out <- .rb_render(table_regression(.rb_coleman()))
  expect_match(
    out,
    "Régression linéaire robuste (estimateur MM)",
    fixed = TRUE
  )
  expect_match(out, "fonction psi bicarrée", fixed = TRUE)
  expect_match(out, "point de rupture de 50", fixed = TRUE)
  out <- .rb_render(table_regression(.rb_carrots()))
  expect_match(out, "Régression logistique robuste", fixed = TRUE)
})

test_that("covariate weights are said, and are not read as case weights", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  fit <- robustbase::glmrob(
    Ysum ~ Age10 + Base4,
    family = poisson,
    data = .rb_data("epilepsy"),
    weights.on.x = "hat"
  )
  out <- .rb_render(table_regression(fit))
  expect_match(out, "weighted in the covariate space", fixed = TRUE)
  expect_false(grepl("Weighted fit", out, fixed = TRUE))
})

test_that("default and opt-in fit statistics of lmrob and glmrob", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("broom")
  fit <- .rb_coleman()
  g <- broom::glance(table_regression(fit))
  expect_equal(g$r.squared.robust, 0.9813841267, tolerance = 1e-9)
  expect_equal(g$adj.r.squared.robust, 0.9747356005, tolerance = 1e-9)
  expect_true(is.na(g$AIC))
  g <- broom::glance(table_regression(
    fit,
    show_fit_stats = c("nobs", "sigma", "n_outliers")
  ))
  expect_equal(g$sigma, 1.133835489, tolerance = 1e-8)
  expect_equal(g$n.outliers, 1)
  out <- .rb_render(table_regression(
    fit,
    show_fit_stats = c("nobs", "r2_robust", "n_outliers")
  ))
  expect_match(out, "R² (robust)", fixed = TRUE)
  expect_match(out, "Outliers (weight < 0.1/n)", fixed = TRUE)

  g <- broom::glance(table_regression(.rb_carrots()))
  expect_equal(g$nobs, 24)
  expect_true(is.na(g$r.squared.robust))
})

# ---- The threshold of the outliers -----------------------------------------

# Boston (MASS), the fits of dev/_source/2026-12-18 (lot robustes). The
# counts are those summary() of robustbase 0.99-7 prints ("N observations
# c(...) are outliers with |weight| <= ... ( < eps)"), read in
# p5_etalon2.out of the lot: 10 under the default 0.1 / n, 13 under
# eps.outlier = 0.1 and under function(n) 50 / n (0.0988), 11 and 15 for
# medv ~ lstat + rm under 0.1 and 0.2.
.rb_boston <- function(formula = medv ~ lstat + rm + crim, eps = NULL) {
  if (is.null(eps)) {
    return(.rb_lmrob(formula, MASS::Boston))
  }
  .rb_lmrob(
    formula,
    MASS::Boston,
    control = robustbase::lmrob.control(eps.outlier = eps)
  )
}

.rb_outlier_row <- function(tab) {
  df <- as.data.frame(tab)
  df[df$variable %in% "n_outliers", , drop = FALSE]
}

test_that("n_outliers counts by the threshold of the fit, as summary() does", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("MASS")
  st <- c("nobs", "n_outliers")
  default <- .rb_boston()
  number <- .rb_boston(eps = 0.1)
  fun <- .rb_boston(eps = function(n) 50 / n)
  expect_identical(as_regression_frame(default)$info$fit_stats$n_outliers, 10L)
  expect_identical(as_regression_frame(number)$info$fit_stats$n_outliers, 13L)
  expect_identical(as_regression_frame(fun)$info$fit_stats$n_outliers, 13L)

  # Default threshold: the label names the rule.
  r <- .rb_outlier_row(table_regression(default, show_fit_stats = st))
  expect_identical(r$label, "Outliers (weight < 0.1/n)")
  expect_equal(r$B, 10)
  # A number: the label prints it.
  r <- .rb_outlier_row(table_regression(number, show_fit_stats = st))
  expect_identical(r$label, "Outliers (weight < 0.1)")
  expect_equal(r$B, 13)
  # A function other than 0.1 / n: its value at n = 506, three significant
  # digits (50 / 506 = 0.098814...).
  r <- .rb_outlier_row(table_regression(fun, show_fit_stats = st))
  expect_identical(r$label, "Outliers (weight < 0.0988)")
  # The rule of lmrob.control() written out is the default; the same
  # threshold typed as a number is printed as a number (0.1 / 506).
  r <- .rb_outlier_row(table_regression(
    .rb_boston(eps = function(nobs) 0.1 / nobs),
    show_fit_stats = st
  ))
  expect_identical(r$label, "Outliers (weight < 0.1/n)")
  r <- .rb_outlier_row(table_regression(
    .rb_boston(eps = 0.1 / 506),
    show_fit_stats = st
  ))
  expect_identical(r$label, "Outliers (weight < 0.000198)")
  expect_equal(r$B, 10)

  # Two fits of one threshold: the label prints it.
  small <- .rb_boston(medv ~ lstat + rm, eps = 0.1)
  r <- .rb_outlier_row(
    table_regression(list(number, small), show_fit_stats = st)
  )
  expect_identical(r$label, "Outliers (weight < 0.1)")
  expect_equal(c(r[["Model 1: B"]], r[["Model 2: B"]]), c(13, 11))
  # Two thresholds: a label without a number.
  wide <- .rb_boston(medv ~ lstat + rm, eps = 0.2)
  r <- .rb_outlier_row(table_regression(
    list(number, wide),
    show_fit_stats = st
  ))
  expect_identical(r$label, "Outliers (weight below each fit's threshold)")
  expect_equal(c(r[["Model 1: B"]], r[["Model 2: B"]]), c(13, 15))
  # The default beside another threshold is two rules too.
  r <- .rb_outlier_row(
    table_regression(list(default, number), show_fit_stats = st)
  )
  expect_identical(r$label, "Outliers (weight below each fit's threshold)")
  # Beside an lm: its threshold heads the row, the lm column has a dash.
  ols <- lm(medv ~ lstat + rm + crim, data = MASS::Boston)
  tab <- table_regression(list(ols, number), show_fit_stats = st)
  r <- .rb_outlier_row(tab)
  expect_identical(r$label, "Outliers (weight < 0.1)")
  expect_true(is.na(r[["Model 1: B"]]))
  expect_equal(r[["Model 2: B"]], 13)
  expect_match(.rb_render(tab), "Outliers \\(weight < 0\\.1\\) │ +– ")
  # In the note (`fit_stats_layout = "note"`), each model its own rule.
  note <- attr(
    table_regression(
      list(default, number),
      show_fit_stats = st,
      fit_stats_layout = "note"
    ),
    "note"
  )
  expect_match(note, "Outliers (weight < 0.1/n)\u00A0=\u00A010", fixed = TRUE)
  expect_match(note, "Outliers (weight < 0.1)\u00A0=\u00A013", fixed = TRUE)
})

test_that("the outliers label follows the language and the decimal mark", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("MASS")
  withr::local_options(spicy.language = "fr")
  st <- c("nobs", "n_outliers")
  lab <- function(...) {
    .rb_outlier_row(table_regression(..., show_fit_stats = st))$label
  }
  number <- .rb_boston(eps = 0.1)
  expect_identical(
    lab(.rb_boston()),
    "Valeurs aberrantes (poids\u00A0<\u00A00,1/n)"
  )
  expect_identical(lab(number), "Valeurs aberrantes (poids\u00A0<\u00A00,1)")
  expect_identical(
    lab(.rb_boston(eps = function(n) 50 / n)),
    "Valeurs aberrantes (poids\u00A0<\u00A00,0988)"
  )
  expect_identical(
    lab(list(number, .rb_boston(medv ~ lstat + rm, eps = 0.2))),
    "Valeurs aberrantes (poids sous le seuil de chaque ajustement)"
  )
  # A typed decimal point wins over the locale, in the label as in the cells.
  expect_identical(
    lab(number, decimal_mark = "."),
    "Valeurs aberrantes (poids\u00A0<\u00A00.1)"
  )
  # Without the fit statistics of a table, the label names the default rule.
  expect_identical(
    fit_stat_label("n_outliers", decimal_mark = ","),
    "Valeurs aberrantes (poids\u00A0<\u00A00,1/n)"
  )
})

test_that("the threshold of the outliers is in no output", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("MASS")
  skip_if_not_installed("broom")
  st <- c("nobs", "n_outliers")
  models <- list(
    lm(medv ~ lstat + rm + crim, data = MASS::Boston),
    .rb_boston(eps = 0.1)
  )
  tab <- table_regression(models, show_fit_stats = st)
  outs <- list(
    glance = broom::glance(tab),
    tidy = broom::tidy(tab),
    as.data.frame = as.data.frame(tab),
    long = table_regression(models, show_fit_stats = st, output = "long"),
    data.frame = table_regression(
      models,
      show_fit_stats = st,
      output = "data.frame"
    )
  )
  for (nm in names(outs)) {
    o <- outs[[nm]]
    text <- c(names(o), unlist(lapply(o, as.character), use.names = FALSE))
    expect_false(any(grepl("eps", text, fixed = TRUE)), label = nm)
  }
  expect_false(grepl("eps", .rb_render(tab), fixed = TRUE))
  if (requireNamespace("flextable", quietly = TRUE)) {
    ft <- table_regression(models, show_fit_stats = st, output = "flextable")
    cells <- unlist(ft$body$dataset, use.names = FALSE)
    expect_false(any(grepl("eps", cells, fixed = TRUE)))
    expect_true(any(cells == "Outliers (weight < 0.1)"))
  }
  # Not a token: asking for it is refused.
  expect_error(
    table_regression(models, show_fit_stats = c("nobs", "n_outliers_eps")),
    class = "spicy_invalid_input"
  )
})

test_that("statistics a robust fit does not have are refused with a reason", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  lm_rob <- .rb_coleman()
  for (tok in c("aic", "bic", "log_lik", "deviance", "r2", "rmse")) {
    expect_error(
      table_regression(lm_rob, show_fit_stats = c("nobs", tok)),
      class = "spicy_invalid_input"
    )
  }
  for (tok in c("sigma", "n_outliers", "r2_robust", "pseudo_r2", "tjur")) {
    expect_error(
      table_regression(.rb_carrots(), show_fit_stats = c("nobs", tok)),
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    table_regression(
      lm(Y ~ ., .rb_data("coleman")),
      show_fit_stats = "r2_robust"
    ),
    class = "spicy_invalid_input"
  )
})


test_that("the remedies of the refusals name what a robust fit has", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  # The glm remedies (McFadden, partial_chi2, CR2) do not apply.
  expect_error(
    table_regression(.rb_carrots(), show_fit_stats = c("nobs", "r2_deviance")),
    "bounded loss",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.rb_coleman(), show_columns = c("b", "r2")),
    "r2_robust",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(.rb_carrots(), show_columns = c("b", "partial_eta2")),
    "Drop the token",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(
      .rb_carrots(),
      vcov = "CR1S",
      cluster = rep(1:4, length.out = 24)
    ),
    "clubSandwich has no method",
    class = "spicy_unsupported_vcov"
  )
})


test_that("a glmrob fit has no R-squared and no nested test", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  expect_error(
    table_regression(.rb_carrots(), show_fit_stats = c("nobs", "adj_r2")),
    "no R\u00b2 of any kind",
    class = "spicy_invalid_input"
  )
})

test_that("a glmrob fit with prior weights is a weighted fit", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  ep <- .rb_data("epilepsy")
  ep$w <- rep(1:2, length.out = nrow(ep))
  # The fit itself warns that Mqle did not converge on these weights; the
  # frame reads what it holds.
  fit <- suppressWarnings(robustbase::glmrob(
    Ysum ~ Age10 + Base4,
    family = poisson,
    data = ep,
    weights = w
  ))
  fr <- as_regression_frame(fit)
  expect_identical(fr$info$weights_kind, "case")
  expect_equal(fr$info$extras$weighted_n, sum(ep$w))
  expect_null(build_robust_estimator_footer_block_from_frames(list()))
})


# ---- 4. Variance, df, intervals, standardized, nested ---------------------

test_that("a variance other than the fit's own is refused, with its reason", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  for (fit in list(.rb_coleman(), .rb_carrots())) {
    expect_error(
      table_regression(fit, vcov = "HC1"),
      "no score function",
      class = "spicy_unsupported_vcov"
    )
    expect_error(
      table_regression(
        fit,
        vcov = "CR1",
        cluster = rep(1:4, length.out = nobs(fit))
      ),
      class = "spicy_unsupported_vcov"
    )
    expect_error(
      table_regression(fit, vcov = "bootstrap"),
      "never refits",
      class = "spicy_unsupported_vcov"
    )
  }
})

test_that("df: lmrob takes residual, glmrob only Inf or a number", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  lm_rob <- .rb_coleman()
  fr <- spicy:::as_regression_frame_validated(lm_rob, df = "residual")
  expect_true(all(.rb_b(fr)$df == 14))
  tab <- table_regression(lm_rob, df = Inf)
  td <- broom::tidy(tab)
  sm <- summary(lm_rob)$coefficients
  expect_equal(
    td$p.value[td$term == "salaryP"],
    2 * stats::pnorm(-abs(sm["salaryP", 3])),
    tolerance = 1e-10
  )
  expect_error(
    table_regression(.rb_carrots(), df = "residual"),
    class = "spicy_unsupported"
  )
  expect_no_error(table_regression(.rb_carrots(), df = 30))
})

test_that("profile intervals, standardized and nested tests are refused", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  lm_rob <- .rb_coleman()
  expect_error(table_regression(lm_rob, ci_method = "profile"))
  expect_error(table_regression(.rb_carrots(), ci_method = "profile"))
  expect_error(
    table_regression(lm_rob, standardized = "refit"),
    class = "spicy_unsupported_standardized"
  )
  expect_error(
    table_regression(.rb_carrots(), standardized = "posthoc"),
    class = "spicy_unsupported_standardized"
  )
  small <- .rb_lmrob(Y ~ salaryP, .rb_data("coleman"))
  expect_error(
    table_regression(list(small, lm_rob), nested = TRUE),
    "lmrob"
  )
})


# ---- 5. AME, exponentiate -------------------------------------------------

test_that("the AME of an lmrob fit is its slope, on the same t test", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("marginaleffects")
  # The data are local to the helper that fits the model.
  skip_if_not_installed("marginaleffects", "1.0.0")
  fr <- as_regression_frame(
    marginaleffects::set_modeldata(.rb_coleman(), .rb_data("coleman")),
    show_columns = c("b", "se", "p", "ame", "ame_se", "ame_p")
  )
  b <- .rb_row(fr, "salaryP")
  a <- fr$coefs[fr$coefs$estimate_type == "ame" & fr$coefs$term == "salaryP", ]
  expect_equal(a$estimate, b$estimate, tolerance = 1e-6)
  # marginaleffects differentiates numerically for a class without its
  # own coefficient setter: the delta-method SE of the slope of coleman
  # reads 0.43101 for the 0.43129 of summary() (Richardson's derivative
  # gives 0.4312868).
  expect_equal(a$std_error, b$std_error, tolerance = 2e-3)
})

test_that("a weighted lmrob with a factor, an interaction and NA rows builds its AME", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("marginaleffects")
  # predict.lmrob() without newdata returns fitted * sqrt(w) on a weighted
  # fit; the AME check reads fitted() instead and must not refuse.
  d <- .rb_data("coleman")
  d$g <- factor(rep(c("a", "b", "c", "d"), 5))
  d$Y[3] <- NA
  d$w <- rep(1:2, 10)
  set.seed(0)
  fit <- robustbase::lmrob(Y ~ salaryP * g + sstatus, data = d, weights = w)
  fr <- as_regression_frame(fit, show_columns = c("b", "se", "ame"))
  expect_identical(fr$info$weights_kind, "case")
  expect_true(any(fr$coefs$estimate_type == "ame"))
  expect_true(any(fr$coefs$is_ref))
  sm <- summary(fit)$coefficients
  b <- .rb_b(fr)
  expect_equal(b$estimate, unname(sm[b$term, 1]), tolerance = 1e-12)
  expect_match(.rb_render(table_regression(fit)), "Weights: w.", fixed = TRUE)
})

test_that("the AME of a glmrob weights each row by its weight and its trials", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("marginaleffects")
  # The MT method writes its spline cache to the working directory.
  withr::local_dir(withr::local_tempdir())
  withr::local_seed(1)
  # The trials and the weights grow with x, and the slope with them.
  d <- data.frame(
    x = seq(-2, 2, length.out = 40),
    m = rep(c(10, 40), each = 20),
    w = rep(c(1, 2), c(15, 25))
  )
  p <- stats::plogis(0.8 * d$x - 0.5)
  d$s <- stats::rbinom(40, d$m, p)
  d$y <- stats::rbinom(40, 1, p)
  d$k <- stats::rpois(40, exp(0.3 + 0.5 * d$x))
  glmrob <- robustbase::glmrob
  binomial <- stats::binomial
  poisson <- stats::poisson
  # The fit, the weight of its rows, and the same fit on cbind() alone.
  written <- list(
    "cbind()" = list(glmrob(cbind(s, m - s) ~ x, binomial, d), d$m),
    "proportion, weights = trials" = list(
      glmrob(s / m ~ x, binomial, d, weights = m),
      d$m,
      glmrob(cbind(s, m - s) ~ x, binomial, d)
    ),
    "cbind(), weights" = list(
      glmrob(cbind(s, m - s) ~ x, binomial, d, weights = w),
      d$m * d$w,
      glmrob(cbind(s * w, (m - s) * w) ~ x, binomial, d)
    ),
    "0/1, weights" = list(
      glmrob(y ~ x, binomial, d, weights = w),
      d$w,
      glmrob(cbind(y * w, (1 - y) * w) ~ x, binomial, d)
    ),
    "Poisson, weights" = list(
      glmrob(k ~ x, poisson, d, weights = w),
      d$w
    ),
    "Poisson, weights, MT" = list(
      # Its starts on random subsamples may not converge.
      suppressWarnings(glmrob(k ~ x, poisson, d, weights = w, method = "MT")),
      d$w
    )
  )
  # The slope averaged over the weights and its SE by the delta method, by
  # hand.
  by_hand <- function(fit, w) {
    X <- stats::model.matrix(fit)
    slope <- function(b) {
      eta <- drop(X %*% b)
      b[["x"]] * stats::weighted.mean(fit$family$mu.eta(eta), w)
    }
    b <- stats::coef(fit)
    J <- vapply(
      1:2,
      function(j) {
        h <- replace(c(0, 0), j, 1e-5)
        (slope(b + h) - slope(b - h)) / 2e-5
      },
      numeric(1)
    )
    c(slope(b), sqrt(drop(J %*% stats::vcov(fit) %*% J)))
  }
  shown <- function(fit) {
    cf <- as_regression_frame(fit, show_columns = c("b", "ame"))$coefs
    unlist(cf[cf$estimate_type == "ame", c("estimate", "std_error")])
  }
  for (id in names(written)) {
    fit <- written[[id]][[1L]]
    w <- written[[id]][[2L]]
    ame <- unname(shown(fit))
    expect_equal(ame[1L], by_hand(fit, w)[1L], tolerance = 1e-5, info = id)
    expect_equal(ame[2L], by_hand(fit, w)[2L], tolerance = 1e-3, info = id)
    if (length(written[[id]]) == 3L) {
      twin <- unname(shown(written[[id]][[3L]]))
      expect_equal(ame, twin, tolerance = 1e-6, info = id)
    }
    # The averages over the rows and over the squared weights are others.
    for (other in list(rep(1, 40), w^2)) {
      expect_gt(abs(by_hand(fit, other)[1L] / ame[1L] - 1), 0.01)
    }
  }
})

test_that("exponentiate gives IRR and MR, and is ignored on an identity link", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  out <- .rb_render(table_regression(.rb_epilepsy(), exponentiate = TRUE))
  expect_match(out, "IRR", fixed = TRUE)
  d <- .rb_data("coleman")
  ga <- robustbase::glmrob(
    I(Y + 10) ~ sstatus,
    family = Gamma(link = "log"),
    data = d
  )
  expect_match(.rb_render(table_regression(ga, exponentiate = TRUE)), "MR")
  gs <- robustbase::glmrob(Y ~ salaryP + sstatus, family = gaussian, data = d)
  expect_warning(
    table_regression(gs, exponentiate = TRUE),
    "identity"
  )
})


# ---- 6. Convergence, aliasing, MT -----------------------------------------

test_that("a non-converged lmrob without standard errors is refused", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  set.seed(0)
  fit <- suppressWarnings(robustbase::lmrob(
    Y ~ .,
    data = .rb_data("coleman"),
    control = robustbase::lmrob.control(max.it = 1)
  ))
  expect_error(
    table_regression(fit),
    "no standard errors",
    class = "spicy_unsupported"
  )
})

test_that("an aliased lmrob coefficient keeps its row, unestimated", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  d <- .rb_data("coleman")
  d$X <- d$salaryP * 2
  fit <- .rb_lmrob(Y ~ salaryP + X + sstatus, d)
  skip_if(!anyNA(stats::coef(fit)), "this robustbase estimates every term")
  fr <- as_regression_frame(fit)
  expect_true(is.na(.rb_row(fr, "X")$estimate))
  expect_false(is.na(.rb_row(fr, "salaryP")$std_error))
  expect_no_error(table_regression(fit))
})

test_that("an MT fit builds its table and writes nothing to the working directory", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("marginaleffects")
  # glmrob(method = "MT") itself writes a spline cache (MTesSpl_*.rda) to
  # the working directory: it runs in a temporary one.
  withr::local_dir(withr::local_tempdir())
  set.seed(1)
  fit <- robustbase::glmrob(
    Ysum ~ Age10 + Base4 + Trt,
    family = poisson,
    data = .rb_data("epilepsy"),
    method = "MT"
  )
  before <- list.files(all.files = TRUE, recursive = TRUE)
  tab <- table_regression(
    fit,
    exponentiate = TRUE,
    show_columns = c("b", "se", "ame", "ame_se")
  )
  expect_identical(list.files(all.files = TRUE, recursive = TRUE), before)
  out <- .rb_render(tab)
  expect_match(out, "MT-estimation", fixed = TRUE)
  expect_match(out, "IRR", fixed = TRUE)
})


# ---- 7. Tables with other classes, rich outputs ---------------------------

test_that("lm, rlm and lmrob share one table with aligned rows", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  skip_if_not_installed("MASS")
  d <- .rb_data("coleman")
  m_lm <- lm(Y ~ ., d)
  m_rlm <- MASS::rlm(Y ~ ., d, method = "MM")
  m_rob <- .rb_lmrob(Y ~ ., d)
  tab <- table_regression(list(m_lm, m_rlm, m_rob))
  st <- as_structured(tab)
  coef_rows <- st$body$.variable[st$body$.row_role != "fit_stat"]
  expect_identical(anyDuplicated(coef_rows[nzchar(coef_rows)]), 0L)
  fr <- as_regression_frame(m_rlm)
  expect_identical(
    fr$info$extras$title_prefix,
    "Robust linear regression (MM-estimator)"
  )
  expect_identical(fr$info$extras$robust_estimator$psi, "bisquare")
})

test_that("the rich engines build an lmrob table", {
  skip_on_cran()
  skip_if_not_installed("robustbase")
  fit <- .rb_coleman()
  stats <- c("nobs", "r2_robust", "n_outliers")
  expect_s3_class(
    table_regression(fit, output = "data.frame", show_fit_stats = stats),
    "data.frame"
  )
  skip_if_not_installed("tinytable")
  expect_s4_class(
    table_regression(fit, output = "tinytable", show_fit_stats = stats),
    "tinytable"
  )
  skip_if_not_installed("flextable")
  expect_s3_class(
    table_regression(fit, output = "flextable", show_fit_stats = stats),
    "flextable"
  )
  skip_if_not_installed("gt")
  expect_s3_class(
    table_regression(fit, output = "gt", show_fit_stats = stats),
    "gt_tbl"
  )
})
