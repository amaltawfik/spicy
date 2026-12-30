# The variance inflation factor of each term (`show_columns = "vif"`,
# R/regression_vif.R), the generalized VIF of Fox and Monette (1992) raised
# to 1 / df.
#
# The classes of this file are checked against an independent
# reference recomputed in the test: `car::vif()`, whose GVIF^(1/(2 df)) is
# the square root of the value, or `performance::check_collinearity()`,
# whose SE factor is, where car has no method for the class. The other
# classes, and those without VIF, are in test-vif_classes.R.

# One data frame for every class: a factor of four levels, correlated
# predictors, eight groups, and an outcome of each type.
.vif_data <- function() {
  withr::with_seed(2026, {
    n <- 240L
    x <- stats::rnorm(n)
    z <- 0.7 * x + stats::rnorm(n)
    g <- factor(cut(x + stats::rnorm(n), 4L, labels = c("a", "b", "c", "d")))
    f <- factor(ifelse(z + stats::rnorm(n) > 0, "yes", "no"))
    id <- factor(rep_len(1:8, n))
    lp <- 0.4 *
      x -
      0.3 * z +
      c(0, 0.2, 0.4, 0.1)[g] +
      0.2 * (f == "yes") +
      rep_len(stats::rnorm(8L, sd = 0.4), n)
    data.frame(
      x = x,
      z = z,
      g = g,
      f = f,
      id = id,
      y = lp + stats::rnorm(n),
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

# The VIF rows of a table: value and df by coefficient.
.vif_rows <- function(tbl) {
  td <- as.data.frame(broom::tidy(tbl))
  td[td$estimate_type == "vif", ]
}

.vif_table <- function(fit, ...) {
  table_regression(fit, show_columns = c("b", "vif"), ...)
}

# The value of each term, by one of its coefficients.
.vif_at <- function(fit, terms, ...) {
  r <- .vif_rows(.vif_table(fit, ...))
  r$estimate[match(terms, r$term)]
}

.vif_car <- function(fit) {
  # car warns that a Cox model has no intercept.
  v <- withCallingHandlers(
    car::vif(fit),
    warning = function(w) {
      if (
        inherits(fit, "coxph") && grepl("No intercept", conditionMessage(w))
      ) {
        invokeRestart("muffleWarning")
      }
    }
  )
  if (is.matrix(v)) unname(v[, 3L]^2) else unname(v)
}

.vif_performance <- function(fit) {
  capture.output(
    v <- performance::check_collinearity(fit, component = "conditional")
  )
  as.data.frame(v)$SE_factor^2
}

# One coefficient of each term of the two right-hand sides.
.vif_f1 <- function(lhs, re = "", env = parent.frame()) {
  stats::as.formula(paste(lhs, "~ x + g + poly(z, 2) + f", re), env = env)
}
.vif_t1 <- c("x", "gc", "poly(z, 2)2", "fyes")
.vif_f2 <- function(lhs, re = "", env = parent.frame()) {
  stats::as.formula(paste(lhs, "~ g + z + splines::ns(x, 3)", re), env = env)
}
.vif_t2 <- c("gb", "z", "splines::ns(x, 3)1")

.expect_vif <- function(fits, reference, tolerance = 1e-8) {
  expect_length(fits, 2L)
  got <- list(.vif_at(fits[[1L]], .vif_t1), .vif_at(fits[[2L]], .vif_t2))
  expect_false(anyNA(unlist(got)))
  expect_equal(got[[1L]], reference(fits[[1L]]), tolerance = tolerance)
  expect_equal(got[[2L]], reference(fits[[2L]]), tolerance = tolerance)
}

test_that("lm and glm: the VIF of car, pinned", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  d <- .vif_data()
  .expect_vif(list(lm(.vif_f1("y"), d), lm(.vif_f2("y"), d)), .vif_car)
  .expect_vif(
    list(
      glm(.vif_f1("bin"), binomial, d),
      glm(.vif_f2("count"), poisson, d)
    ),
    .vif_car
  )
  # A public data set, to four decimals.
  m <- transform(mtcars, cyl = factor(cyl))
  r <- .vif_rows(.vif_table(lm(mpg ~ cyl + wt + hp, m)))
  expect_identical(r$term, c("cyl6", "cyl8", "wt", "hp"))
  expect_equal(
    r$estimate,
    c(2.2596043, 2.2596043, 2.5808765, 3.4960143),
    tolerance = 1e-5
  )
  expect_identical(r$df, c(2, 2, 1, 1))
})

test_that("glm.nb and polr: the VIF of car", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("MASS")
  d <- .vif_data()
  .expect_vif(
    list(MASS::glm.nb(.vif_f1("count"), d), MASS::glm.nb(.vif_f2("count"), d)),
    .vif_car
  )
  # car reads the Hessian that polr() differentiates numerically, the table
  # its own (.polr_vcov()): they differ by 1e-7 here.
  .expect_vif(
    list(
      MASS::polr(.vif_f1("ord"), d, Hess = TRUE),
      MASS::polr(.vif_f2("ord"), d, Hess = TRUE)
    ),
    .vif_car,
    tolerance = 1e-3
  )
})

test_that("lmer and glmer: the VIF of car", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("lme4")
  skip_if_not_installed("lmerTest")
  d <- .vif_data()
  .expect_vif(
    list(
      lmerTest::lmer(.vif_f1("y", "+ (1 | id)"), d),
      lmerTest::lmer(.vif_f2("y", "+ (1 | id)"), d)
    ),
    .vif_car
  )
  lmm <- lme4::lmer(.vif_f1("y", "+ (1 | id)"), d)
  expect_equal(.vif_at(lmm, .vif_t1), .vif_car(lmm), tolerance = 1e-8)
  .expect_vif(
    list(
      lme4::glmer(.vif_f1("bin", "+ (1 | id)"), d, binomial),
      lme4::glmer(.vif_f2("bin", "+ (1 | id)"), d, binomial)
    ),
    .vif_car
  )
})

test_that("glmmTMB: the VIF of performance, conditional part", {
  skip_on_cran()
  skip_if_not_installed("performance")
  skip_if_not_installed("broom")
  skip_if_not_installed("glmmTMB")
  d <- .vif_data()
  .expect_vif(
    list(
      glmmTMB::glmmTMB(.vif_f1("y", "+ (1 | id)"), d),
      glmmTMB::glmmTMB(
        .vif_f2("count", "+ (1 | id)"),
        d,
        family = glmmTMB::nbinom2
      )
    ),
    .vif_performance
  )
  zi <- glmmTMB::glmmTMB(
    count ~ mined + DOP + spp + (1 | site),
    ziformula = ~ mined + DOP,
    family = poisson,
    data = glmmTMB::Salamanders
  )
  expect_equal(
    .vif_at(zi, c("minedno", "DOP", "sppPR")),
    .vif_performance(zi),
    tolerance = 1e-8
  )
})

test_that("lme and coxph: the VIF of performance, equal to that of car", {
  skip_on_cran()
  skip_if_not_installed("performance")
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("nlme")
  skip_if_not_installed("survival")
  d <- .vif_data()
  lme <- list(
    nlme::lme(y ~ x + g + poly(z, 2) + f, random = ~ 1 | id, data = d),
    nlme::lme(y ~ g + z + splines::ns(x, 3), random = ~ 1 | id, data = d)
  )
  .expect_vif(lme, .vif_performance)
  .expect_vif(lme, .vif_car)
  d$s <- survival::Surv(d$time, d$event)
  cox <- list(
    survival::coxph(.vif_f1("s"), d),
    survival::coxph(.vif_f2("s"), d)
  )
  .expect_vif(cox, .vif_performance)
  .expect_vif(cox, .vif_car)
  # Strata take no coefficient.
  st <- survival::coxph(s ~ strata(id) + x + g + poly(z, 2) + f, d)
  expect_equal(.vif_at(st, .vif_t1), .vif_performance(st), tolerance = 1e-8)
})

test_that("clm: the VIF of performance", {
  skip_on_cran()
  skip_if_not_installed("performance")
  skip_if_not_installed("broom")
  skip_if_not_installed("ordinal")
  d <- .vif_data()
  .expect_vif(
    list(
      ordinal::clm(.vif_f1("ord"), data = d),
      ordinal::clm(.vif_f2("ord"), data = d, link = "probit")
    ),
    .vif_performance
  )
  # The nominal effects are thresholds, not terms of the location.
  nom <- ordinal::clm(
    rating ~ temp + judge,
    nominal = ~contact,
    data = ordinal::wine
  )
  expect_equal(
    .vif_at(nom, c("tempwarm", "judge2")),
    .vif_performance(nom),
    tolerance = 1e-8
  )
})

test_that("survreg: the VIF of performance, without the scale", {
  skip_on_cran()
  skip_if_not_installed("performance")
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  skip_if_not_installed("survival")
  d <- .vif_data()
  d$s <- survival::Surv(d$time, d$event)
  fits <- list(
    survival::survreg(.vif_f1("s"), d),
    survival::survreg(.vif_f2("s"), d, dist = "lognormal")
  )
  .expect_vif(fits, .vif_performance)
  # By hand, on the block of the coefficients: columns of each term.
  by_hand <- function(fit, cols) {
    nm <- names(stats::coef(fit))
    R <- stats::cov2cor(stats::vcov(fit)[nm, nm][-1L, -1L])
    vapply(
      cols,
      function(i) {
        block <- function(j) det(R[j, j, drop = FALSE])
        (block(i) * block(-i) / det(R))^(1 / length(i))
      },
      numeric(1)
    )
  }
  .expect_vif(fits, function(fit) {
    by_hand(
      fit,
      if (identical(fit, fits[[1L]])) {
        list(1L, 2:4, 5:6, 7L)
      } else {
        list(1:3, 4L, 5:7)
      }
    )
  })
  # A fixed scale is no parameter: every reference agrees.
  exp_fits <- list(
    survival::survreg(.vif_f1("s"), d, dist = "exponential"),
    survival::survreg(.vif_f2("s"), d, dist = "exponential")
  )
  .expect_vif(exp_fits, .vif_performance)
  .expect_vif(exp_fits, .vif_car)
  # One scale per stratum, strata() first: it takes a term, no coefficient.
  st <- survival::survreg(s ~ strata(f) + x + g + poly(z, 2), d)
  t3 <- c("x", "gc", "poly(z, 2)2")
  expect_equal(.vif_at(st, t3), .vif_performance(st), tolerance = 1e-8)
  expect_equal(
    .vif_at(st, t3),
    by_hand(st, list(1L, 2:4, 5:6)),
    tolerance = 1e-8
  )
  # An interaction with the strata, and a robust variance.
  int <- survival::survreg(s ~ x * strata(f) + z + g, d)
  expect_setequal(.vif_rows(.vif_table(int))$term, c("z", "gb", "gc", "gd"))
  expect_equal(
    .vif_at(int, c("z", "gb")),
    by_hand(int, list(2L, 3:5)),
    tolerance = 1e-8
  )
  rob <- survival::survreg(s ~ cluster(id) + x + g + z, d)
  expect_equal(
    .vif_at(rob, c("x", "gb", "z")),
    .vif_at(survival::survreg(s ~ x + g + z, d), c("x", "gb", "z")),
    tolerance = 1e-8
  )
})

test_that("a survreg without VIF gives the reason", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .vif_data()
  d$s <- survival::Surv(d$time, d$event)
  reason <- function(f) .vif_of_fit(survival::survreg(f, d))$reason
  expect_match(reason(s ~ 0 + x + z), "no intercept")
  expect_match(reason(s ~ x + z + I(2 * x)), "aliased")
  expect_match(reason(s ~ strata(f) + g), "fewer than two terms")
})

test_that("the VIF keeps the model's own variance and ignores the coding", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("survival")
  d <- .vif_data()
  fit <- lm(.vif_f1("y"), d)
  own <- .vif_at(fit, .vif_t1)
  expect_equal(.vif_at(fit, .vif_t1, vcov = "HC3"), own, tolerance = 1e-12)
  helm <- lm(.vif_f1("y"), d, contrasts = list(g = "contr.sum"))
  expect_equal(
    .vif_at(helm, c("x", "g2", "poly(z, 2)2", "fyes")),
    own,
    tolerance = 1e-8
  )
  # A Cox fit with a robust variance of its own keeps the model's beside it.
  d$s <- survival::Surv(d$time, d$event)
  cox <- survival::coxph(s ~ x + g + z, d)
  rob <- survival::coxph(s ~ x + g + z, d, cluster = id)
  expect_equal(
    .vif_at(rob, c("x", "gb", "z")),
    .vif_at(cox, c("x", "gb", "z")),
    tolerance = 1e-8
  )
  # The exponentiation and the adjustment of the p-values leave it alone.
  g <- glm(bin ~ x + g + z, binomial, d)
  r <- .vif_rows(.vif_table(g, exponentiate = TRUE, p_adjust = "holm"))
  expect_equal(
    r$estimate,
    .vif_rows(.vif_table(g))$estimate,
    tolerance = 1e-12
  )
  expect_false(any(r$exponentiated))
  expect_true(all(is.na(r$p.value)))
})

test_that("the value stands on the header of a factor, once", {
  skip_on_cran()
  m <- transform(mtcars, cyl = factor(cyl))
  b <- lm(mpg ~ cyl + poly(wt, 2), m)
  ref <- .vif_of_fit(b)$rows
  shown <- capture.output(print(.vif_table(b)))
  line <- function(rx) grep(rx, shown, value = TRUE)
  two <- formatC(ref$estimate[1L], format = "f", digits = 2L)
  expect_match(line("cyl:"), two, fixed = TRUE)
  expect_match(line("poly\\(wt, 2\\):"), two, fixed = TRUE)
  # Neither the levels nor the intercept carry it: B is the last number.
  expect_match(line("Intercept"), "[0-9]+\\.[0-9]{2} *$")
  expect_false(any(grepl(two, line("^ +[68] "), fixed = TRUE)))
  # The flat layout has no header: each row of the term carries it.
  flat <- capture.output(print(.vif_table(b, factor_layout = "flat")))
  expect_length(grep(two, flat, fixed = TRUE), 4L)
  # `digits` governs its decimals.
  three <- capture.output(print(.vif_table(b, digits = 3L)))
  expect_match(
    grep("cyl:", three, value = TRUE),
    formatC(ref$estimate[1L], format = "f", digits = 3L),
    fixed = TRUE
  )
})

test_that("the terms of an interaction have no VIF, and the note says so", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  d <- .vif_data()
  fit <- lm(y ~ x * f + z + g, d)
  tbl <- .vif_table(fit)
  r <- .vif_rows(tbl)
  expect_setequal(r$term, c("z", "gb", "gc", "gd"))
  ref <- car::vif(fit)
  expect_equal(
    r$estimate[match(c("z", "gb"), r$term)],
    unname(ref[c("z", "g"), 3L]^2),
    tolerance = 1e-8
  )
  note <- gsub("\u00A0", " ", attr(tbl, "note"))
  expect_match(
    note,
    paste0(
      "VIF of a term with several coefficients: generalized variance ",
      "inflation factor (Fox & Monette 1992) raised to the power 1/df, ",
      "where df is the number of coefficients. VIF not shown for the terms ",
      "that take part in an interaction."
    ),
    fixed = TRUE
  )
  expect_match(note, "VIF = variance inflation factor", fixed = TRUE)
  plain <- gsub("\u00A0", " ", attr(.vif_table(lm(y ~ z + g, d)), "note"))
  expect_match(plain, "Fox & Monette 1992", fixed = TRUE)
  expect_no_match(plain, "interaction")
  # Terms of one coefficient have the ordinary VIF: the abbreviation alone.
  one <- gsub("\u00A0", " ", attr(.vif_table(lm(y ~ x + z, d)), "note"))
  expect_match(one, "VIF = variance inflation factor", fixed = TRUE)
  expect_no_match(one, "Monette")
  # Nor is it there when `keep` leaves such terms alone.
  mixed <- lm(y ~ x + z + g, d)
  expect_no_match(attr(.vif_table(mixed, keep = "^z$"), "note"), "Monette")
  expect_match(attr(.vif_table(mixed, keep = "^g"), "note"), "Monette")
  # The sentence comes once for several models, one with a factor.
  two <- attr(.vif_table(list(lm(y ~ x + z, d), lm(y ~ x + g, d))), "note")
  expect_length(gregexpr("Monette", two)[[1L]], 1L)
  expect_match(two, "Monette")
  # Every term in the interaction: an empty column and the sentence alone.
  all_in <- .vif_table(lm(y ~ x * f, d))
  expect_identical(nrow(.vif_rows(all_in)), 0L)
  expect_match(attr(all_in, "note"), "take part in an interaction")
  expect_no_match(attr(all_in, "note"), "Monette")
  # A term nested in a three-way interaction, and one outside it.
  three <- .vif_rows(.vif_table(lm(y ~ x * f * z + g, d)))
  expect_setequal(three$term, c("gb", "gc", "gd"))
  # No column, no sentence.
  expect_no_match(attr(table_regression(fit), "note"), "VIF")
})

test_that("a renamed header opens the sentences of the note", {
  skip_on_cran()
  d <- .vif_data()
  tbl <- .vif_table(
    lm(y ~ x * f + z + g, d),
    column_labels = c(vif = "Inflation")
  )
  note <- attr(tbl, "note")
  expect_match(
    note,
    "Inflation of a term with several coefficients",
    fixed = TRUE
  )
  expect_match(note, "Inflation not shown for the terms", fixed = TRUE)
  expect_no_match(note, "VIF")
})

test_that("a stacked table merges the sentences of the note", {
  skip_on_cran()
  d <- .vif_data()
  tbl <- table_regression(
    list(lm(y ~ x + z + g, d), lm(y ~ x * f + z + g, d)),
    show_columns = c("b", "vif"),
    layout = "stacked"
  )
  note <- attr(tbl, "note")
  expect_length(gregexpr("Monette", note)[[1L]], 1L)
  expect_match(note, "Model 2: VIF not shown", fixed = TRUE)
})

test_that("a model without VIF leaves its cells empty with a reason", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .vif_data()
  empty <- function(fit, reason) {
    expect_warning(
      tbl <- .vif_table(fit),
      reason,
      class = "spicy_undefined_stat"
    )
    expect_identical(nrow(.vif_rows(tbl)), 0L)
    expect_no_match(attr(tbl, "note"), "Monette")
  }
  empty(lm(y ~ 0 + x + z, d), "the model has no intercept")
  empty(glm(bin ~ 0 + x + z, binomial, d), "the model has no intercept")
  empty(lm(y ~ g, d), "fewer than two terms")
  empty(lm(y ~ x + z + I(2 * x), d), "an aliased coefficient")
  # A table of one model does not name it, a table of several does, by the
  # name it was given or its position, stacked or not.
  a <- lm(y ~ x, d)
  b <- lm(y ~ x + z, d)
  warned <- function(models, text, ...) {
    expect_warning(
      tbl <- .vif_table(models, ...),
      text,
      fixed = TRUE,
      class = "spicy_undefined_stat"
    )
    tbl
  }
  warned(a, "The VIF is not computed: the model has fewer than two terms.")
  two <- warned(list(a, b), "The VIF of Model 1 is not computed")
  expect_identical(unique(.vif_rows(two)$model_id), "M2")
  warned(list(b, Crude = a), "The VIF of Crude is not computed")
  warned(
    list(b, a),
    "The VIF of Model 2 is not computed",
    layout = "stacked"
  )
})

test_that("a column dropped from a rank-deficient design counts as aliased", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("lme4")
  d <- .vif_data()
  d$x2 <- 2 * d$x
  expect_warning(
    pl <- MASS::polr(ord ~ x + z + x2, d, Hess = TRUE),
    "rank"
  )
  expect_match(.vif_of_fit(pl)$reason, "aliased")
  expect_message(mm <- lme4::lmer(y ~ x + z + x2 + (1 | id), d), "deficient")
  expect_match(.vif_of_fit(mm)$reason, "aliased")
})

test_that("the VIF of a fit that lost its data or its variance is undefined", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  hidden <- .vif_data()
  lost <- nlme::lme(
    y ~ x + z,
    random = ~ 1 | id,
    data = hidden,
    keep.data = FALSE
  )
  rm(hidden)
  expect_match(.vif_of_fit(lost)$reason, "cannot be read")
  d <- .vif_data()
  fit <- glm(bin ~ x + z, binomial, d)
  # The covariance is set in the mean model: what a damaged fit returns
  # depends on the LAPACK of the platform.
  m <- .vif_mean_model(fit)
  expect_null(.vif_of_fit(fit)$reason)
  nan <- m
  nan$V[] <- NaN
  local_mocked_bindings(.vif_mean_model = function(fit) nan)
  expect_match(.vif_of_fit(fit)$reason, "covariance matrix .* not finite")
  # Every correlation equal to 1: the determinant is exactly 0.
  ones <- m
  ones$V[] <- 1
  local_mocked_bindings(.vif_mean_model = function(fit) ones)
  expect_match(.vif_of_fit(fit)$reason, "covariance matrix .* singular")
})

test_that("every VIF row is that of a coefficient row of the table", {
  skip_on_cran()
  skip_if_not_installed("broom")
  d <- .vif_data()
  fit <- lm(y ~ x + z + g, d)
  full <- .vif_rows(.vif_table(fit))
  # Rows selected away take their VIF with them, the others keep theirs.
  kept <- .vif_rows(.vif_table(fit, keep = "^z$"))
  expect_identical(kept$term, "z")
  expect_equal(
    kept$estimate,
    full$estimate[full$term == "z"],
    tolerance = 1e-12
  )
  expect_identical(.vif_rows(.vif_table(fit, drop = "^g"))$term, c("x", "z"))
  # Without the B column.
  alone <- .vif_rows(table_regression(fit, show_columns = "vif"))
  expect_identical(alone$term, full$term)
  expect_equal(alone$estimate, full$estimate, tolerance = 1e-12)
  # A coefficient that has no row in the frame adds none.
  frame <- as_regression_frame(fit)
  frame$coefs <- frame$coefs[frame$coefs$term != "z", ]
  out <- .attach_vif_to_frame(frame, fit, "vif")$coefs
  expect_false(anyNA(out$term))
  expect_identical(
    out$term[out$estimate_type == "vif"],
    c("x", "gb", "gc", "gd")
  )
})

test_that("a zero-inflation part and strata add no VIF row", {
  skip_on_cran()
  skip_if_not_installed("broom")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("survival")
  zi <- glmmTMB::glmmTMB(
    count ~ mined + DOP + (1 | site),
    ziformula = ~ mined + DOP,
    family = poisson,
    data = glmmTMB::Salamanders
  )
  expect_identical(.vif_rows(.vif_table(zi))$term, c("minedno", "DOP"))
  d <- .vif_data()
  st <- survival::coxph(
    survival::Surv(time, event) ~ x * strata(f) + z + g,
    d
  )
  expect_identical(.vif_rows(.vif_table(st))$term, c("z", "gb", "gc", "gd"))
})

test_that("a class without VIF is refused, or left empty beside another", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("broom")
  d <- .vif_data()
  refused <- function(fit, cls) {
    expect_error(
      .vif_table(fit),
      paste0("`\"vif\"` in `show_columns` is not available for `", cls, "`"),
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  des <- survey::svydesign(ids = ~1, weights = ~1, data = d)
  svy <- survey::svyglm(y ~ x + z, design = des)
  refused(svy, "svyglm")
  expect_warning(
    tbl <- .vif_table(list(lm(y ~ x + z, d), svy)),
    "not computed for model 2 (class `svyglm`): its cells are left empty",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
  expect_identical(unique(.vif_rows(tbl)$model_id), "M1")
  expect_warning(
    .vif_table(list(svy, lm(y ~ x + z, d), svy)),
    "their cells are left empty",
    class = "spicy_undefined_stat"
  )
})

test_that("the screens and the pooled models refuse the token", {
  skip_on_cran()
  d <- .vif_data()
  expect_error(
    table_regression_uv(
      d,
      outcome = "y",
      predictors = c("x", "g"),
      show_columns = c("b", "vif")
    ),
    "univariable models or of several outcomes",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      d,
      outcomes = c("y", "count"),
      exposure = "x",
      show_columns = c("b", "vif")
    ),
    "univariable models or of several outcomes",
    class = "spicy_invalid_input"
  )
  skip_if_not_installed("mice")
  imp <- mice::mice(mice::nhanes, m = 2L, printFlag = FALSE, seed = 1)
  mi <- with(imp, lm(bmi ~ age + chl))
  expect_error(
    .vif_table(mi),
    "not available for a model fitted on imputed data",
    class = "spicy_unsupported"
  )
  expect_warning(
    .vif_table(list(mi, lm(y ~ x + z, d))),
    "model 1 (class `lm`, fitted on imputed data)",
    fixed = TRUE,
    class = "spicy_undefined_stat"
  )
})

test_that("tidy(), the long output and inline() carry the value and its df", {
  skip_on_cran()
  skip_if_not_installed("car")
  skip_if_not_installed("broom")
  m <- transform(mtcars, cyl = factor(cyl))
  fit <- lm(mpg ~ cyl + wt + hp, m)
  tbl <- .vif_table(fit)
  r <- .vif_rows(tbl)
  # The raw generalized factor follows from the two.
  expect_equal(
    r$estimate[c(1L, 3L, 4L)]^r$df[c(1L, 3L, 4L)],
    unname(car::vif(fit)[, "GVIF"]),
    tolerance = 1e-8
  )
  long <- table_regression(
    fit,
    show_columns = c("b", "vif"),
    output = "long"
  )
  long <- long[long$estimate_type == "vif", ]
  expect_equal(long$estimate, r$estimate, tolerance = 1e-12)
  expect_identical(long$df, r$df)
  two <- formatC(r$estimate, format = "f", digits = 2L)
  expect_identical(inline(tbl, cyl, column = "vif"), two[1L])
  expect_identical(inline(tbl, cyl, "6", column = "vif"), two[1L])
  expect_identical(inline(tbl, wt, column = "vif"), two[3L])
  s <- as_structured(tbl)$body
  expect_equal(s$VIF[s$Variable == "cyl:"], r$estimate[1L], tolerance = 1e-12)
})

test_that("the rich outputs show the value, Excel as a number", {
  skip_on_cran()
  m <- transform(mtcars, cyl = factor(cyl))
  fit <- lm(mpg ~ cyl + wt + hp, m)
  v <- .vif_of_fit(fit)$rows
  value <- v$estimate[v$term == "cyl6"]
  two <- formatC(value, format = "f", digits = 2L)
  skip_if_not_installed("tinytable")
  tt <- .vif_table(fit, output = "tinytable")
  at <- function(dat) which(trimws(dat[[1L]]) == "cyl:")
  expect_identical(tt@names, c("Variable", "B", "VIF"))
  expect_match(tt@data[[3L]][at(tt@data)], two, fixed = TRUE)
  skip_if_not_installed("gt")
  g <- .vif_table(fit, output = "gt")
  expect_match(as.character(gt::as_raw_html(g)), two, fixed = TRUE)
  skip_if_not_installed("flextable")
  ft <- .vif_table(fit, output = "flextable")
  cells <- unlist(ft$body$dataset, use.names = FALSE)
  expect_true(any(grepl(two, cells, fixed = TRUE)))
  skip_if_not_installed("openxlsx2")
  path <- withr::local_tempfile(fileext = ".xlsx")
  .vif_table(fit, output = "excel", excel_path = path)
  wb <- openxlsx2::wb_load(path)
  cc <- wb$worksheets[[1L]]$sheet_data$cc
  num <- suppressWarnings(as.numeric(cc$v))
  hit <- which(abs(num - value) < 1e-8 & cc$c_t %in% "")
  expect_length(hit, 1L)
})

test_that("a French table has its header, its note and its comma", {
  skip_on_cran()
  withr::local_options(spicy.language = "fr")
  d <- .vif_data()
  tbl <- .vif_table(lm(y ~ x * f + z + g, d), decimal_mark = ",")
  note <- gsub("[\u00A0\u202F]", " ", attr(tbl, "note"))
  expect_match(
    note,
    paste0(
      "VIF d'un terme \u00E0 plusieurs coefficients : facteur d'inflation de ",
      "la variance g\u00E9n\u00E9ralis\u00E9 (Fox et Monette 1992) \u00E9lev\u00E9 ",
      "\u00E0 la puissance 1/ddl, o\u00F9 ddl est le nombre de coefficients. ",
      "VIF non rapport\u00E9 pour les termes qui entrent dans une interaction."
    ),
    fixed = TRUE
  )
  expect_match(note, "VIF = facteur d'inflation de la variance", fixed = TRUE)
  expect_match(inline(tbl, "g", column = "vif"), "^[0-9]+,[0-9]{2}$")
})
