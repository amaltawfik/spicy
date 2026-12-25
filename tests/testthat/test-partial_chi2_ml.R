# The term-level chi-square (`partial_chi2`) of coxph, survreg and polr,
# and the Wald test that replaces the likelihood ratio (and the classical
# partial F) under a robust variance, glm and lm included
# (R/regression_partial.R).
#
# Benchmarks: the lung data without ph.ecog = 3 (`Surv(time, status) ~
# age + ecog`) and the housing data (`Sat ~ Infl + Type + Cont`, weights
# `Freq`). Each value is pinned and recomputed in the test, independently
# of the package: `car::Anova(type = 2)`, `drop1(test = "Chisq")`, or
# b' V^-1 b on the columns of the term.

.pchi_lung <- function() {
  d <- subset(survival::lung, ph.ecog != 3)
  d$ecog <- factor(d$ph.ecog)
  d
}

# The partial chi-square of each row of a table, by coefficient name.
.pchi_rows <- function(tbl) {
  x <- broom::tidy(tbl)
  x <- x[x$estimate_type == "partial_chi2", ]
  stats::setNames(x$estimate, x$term)
}

.pchi_df <- function(tbl) {
  x <- broom::tidy(tbl)
  x <- x[x$estimate_type == "partial_chi2", ]
  stats::setNames(x$df, x$term)
}

# The definition of the chi-square in the note of a table.
.pchi_legend <- function(tbl) {
  note <- attr(tbl, "note")
  rx <- paste0(nb("\u03C7\u00B2 = "), "[^;.\u00A0]+")
  regmatches(note, gregexpr(rx, note))[[1L]]
}

# b' V^-1 b on the coefficients `cols`.
.wald_by_hand <- function(b, V, cols) {
  bb <- b[cols]
  drop(crossprod(bb, solve(V[cols, cols], bb)))
}

# The value of `expr` and the warnings it gave, muffled.
.with_warnings <- function(expr) {
  warned <- list()
  value <- withCallingHandlers(
    expr,
    warning = function(w) {
      warned[[length(warned) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warned)
}

# The note of a table with its no-break spaces as plain spaces.
.plain_note <- function(tbl) {
  gsub("[\u00A0\u202F]", " ", attr(tbl, "note"))
}

test_that("coxph: the Type II likelihood ratio of car::Anova and drop1", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  tbl <- table_regression(fit, show_columns = c("b", "partial_chi2"))
  chi <- .pchi_rows(tbl)
  expect_gt(length(chi), 0L)
  expect_equal(unname(chi["ecog1"]), 13.7689, tolerance = 1e-5)
  expect_identical(unname(.pchi_df(tbl)["ecog1"]), 2)
  ref <- car::Anova(fit, type = 2, test.statistic = "LR")
  expect_equal(unname(chi["ecog1"]), ref["ecog", "LR Chisq"], tolerance = 1e-8)
  expect_equal(unname(chi["age"]), ref["age", "LR Chisq"], tolerance = 1e-8)
  dr <- stats::drop1(fit, test = "Chisq")
  expect_equal(unname(chi["ecog2"]), dr["ecog", "LRT"], tolerance = 1e-8)
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial likelihood-ratio chi-squared (Type II)")
  )
})

test_that("survreg: the Type II likelihood ratio of car::Anova and drop1", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age + ecog,
    data = d
  )
  chi <- .pchi_rows(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_gt(length(chi), 0L)
  expect_equal(unname(chi["ecog1"]), 13.7566, tolerance = 1e-5)
  ref <- car::Anova(fit, type = 2, test.statistic = "LR")
  expect_equal(unname(chi["ecog1"]), ref["ecog", "LR Chisq"], tolerance = 1e-8)
  dr <- stats::drop1(fit, test = "Chisq")
  expect_equal(unname(chi["age"]), dr["age", "LRT"], tolerance = 1e-8)
})

test_that("polr: the Type II likelihood ratio, weights kept", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("car")
  fit <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  tbl <- table_regression(fit, show_columns = c("b", "partial_chi2"))
  chi <- .pchi_rows(tbl)
  expect_gt(length(chi), 0L)
  expect_equal(unname(chi["InflHigh"]), 108.239, tolerance = 1e-5)
  expect_equal(unname(chi["TypeAtrium"]), 55.910, tolerance = 1e-5)
  expect_identical(unname(.pchi_df(tbl)["TypeAtrium"]), 3)
  ref <- car::Anova(fit, type = 2)
  expect_equal(
    unname(chi["InflHigh"]),
    ref["Infl", "LR Chisq"],
    tolerance = 1e-6
  )
  expect_equal(
    unname(chi["ContHigh"]),
    ref["Cont", "LR Chisq"],
    tolerance = 1e-6
  )
})

test_that("Type II with an interaction: the main effect without its relatives", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age * ecog + sex,
    data = d
  )
  chi <- .pchi_rows(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_gt(length(chi), 0L)
  ref <- car::Anova(fit, type = 2, test.statistic = "LR")
  expect_equal(unname(chi["ecog1"]), ref["ecog", "LR Chisq"], tolerance = 1e-6)
  expect_equal(unname(chi["age"]), ref["age", "LR Chisq"], tolerance = 1e-6)
  expect_equal(
    unname(chi["age:ecog1"]),
    ref["age:ecog", "LR Chisq"],
    tolerance = 1e-6
  )
  # By hand: ecog is tested between the models without age:ecog, with and
  # without ecog.
  f0 <- survival::coxph(survival::Surv(time, status) ~ age + sex, data = d)
  f1 <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog + sex,
    data = d
  )
  lr <- 2 * (as.numeric(stats::logLik(f1)) - as.numeric(stats::logLik(f0)))
  expect_equal(unname(chi["ecog1"]), lr, tolerance = 1e-8)
  expect_equal(unname(chi["ecog1"]), 15.5608, tolerance = 1e-5)
})

test_that("the refit keeps the rows of the model and its strata", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  # wt.loss has missing values: the refit without it keeps them out.
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog + wt.loss,
    data = d
  )
  chi <- .pchi_rows(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_gt(length(chi), 0L)
  ref <- car::Anova(fit, type = 2, test.statistic = "LR")
  expect_equal(
    unname(chi["wt.loss"]),
    ref["wt.loss", "LR Chisq"],
    tolerance = 1e-8
  )
  expect_equal(unname(chi["ecog1"]), 12.7264, tolerance = 1e-5)
  # strata(), integer weights and Breslow ties, as drop1() refits them.
  d$w <- rep_len(1:3, nrow(d))
  fs <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog + strata(sex),
    data = d,
    weights = w,
    ties = "breslow"
  )
  chi <- .pchi_rows(table_regression(fs, show_columns = c("b", "partial_chi2")))
  dr <- stats::drop1(fs, test = "Chisq")
  expect_equal(unname(chi["ecog1"]), dr["ecog", "LRT"], tolerance = 1e-8)
  # survreg with `subset` and a log-normal distribution.
  sv <- survival::survreg(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    subset = sex == 1,
    dist = "lognormal"
  )
  chi <- .pchi_rows(table_regression(sv, show_columns = c("b", "partial_chi2")))
  dr <- stats::drop1(sv, test = "Chisq")
  expect_equal(unname(chi["age"]), dr["age", "LRT"], tolerance = 1e-8)
})

test_that("the Wald hypothesis matrix reproduces car::Anova(test.statistic = 'Wald')", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  sv <- survival::survreg(survival::Surv(time, status) ~ age + ecog, data = d)
  w_cx <- .term_wald_test(cx, "ecog", stats::vcov(cx))
  w_sv <- .term_wald_test(sv, "ecog", stats::vcov(sv))
  expect_equal(w_cx$chi2, 14.1272, tolerance = 1e-5)
  expect_equal(w_sv$chi2, 14.0459, tolerance = 1e-5)
  expect_equal(
    w_cx$chi2,
    car::Anova(cx, type = 2, test.statistic = "Wald")["ecog", "Chisq"],
    tolerance = 1e-8
  )
  expect_equal(
    w_sv$chi2,
    car::Anova(sv, type = 2, test.statistic = "Wald")["ecog", "Chisq"],
    tolerance = 1e-8
  )
  # With an interaction, the main effect is tested in the V-orthogonal
  # complement of its relatives, as car does.
  ci <- survival::coxph(
    survival::Surv(time, status) ~ age * ecog + sex,
    data = d
  )
  expect_equal(
    .term_wald_test(ci, "ecog", stats::vcov(ci))$chi2,
    car::Anova(ci, type = 2, test.statistic = "Wald")["ecog", "Chisq"],
    tolerance = 1e-8
  )
})

test_that("a robust variance gives the Wald test of that variance", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("sandwich")
  d <- .pchi_lung()
  # The fit's own cluster-robust variance (Lin-Wei).
  cx <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    cluster = inst
  )
  tbl <- table_regression(cx, show_columns = c("b", "partial_chi2"))
  chi <- .pchi_rows(tbl)
  expect_gt(length(chi), 0L)
  b <- stats::coef(cx)
  expect_equal(
    unname(chi["ecog1"]),
    .wald_by_hand(b, stats::vcov(cx), c("ecog1", "ecog2")),
    tolerance = 1e-8
  )
  expect_equal(unname(chi["ecog1"]), 15.5884, tolerance = 1e-5)
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial Wald chi-squared (Type II)")
  )
  # `vcov = "CR1"` on a survreg fit: the cluster sandwich of the table.
  sv <- survival::survreg(survival::Surv(time, status) ~ age + ecog, data = d)
  cl <- rep_len(1:20, nrow(d))
  tbl <- table_regression(
    sv,
    vcov = "CR1",
    cluster = cl,
    show_columns = c("b", "partial_chi2")
  )
  chi <- .pchi_rows(tbl)
  # The sandwich of a survreg comes without names: the coefficients, then
  # the log scale.
  b <- stats::coef(sv)
  V <- sandwich::vcovCL(sv, cluster = cl, type = "HC0")[
    seq_along(b),
    seq_along(b)
  ]
  dimnames(V) <- list(names(b), names(b))
  expect_equal(
    unname(chi["ecog1"]),
    .wald_by_hand(stats::coef(sv), V, c("ecog1", "ecog2")),
    tolerance = 1e-6
  )
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial Wald chi-squared (Type II)")
  )
})

test_that("Type III is the Wald test, as for the mixed models", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  tbl <- table_regression(
    cx,
    partial_type = "III",
    show_columns = c("b", "partial_chi2")
  )
  chi <- .pchi_rows(tbl)
  expect_gt(length(chi), 0L)
  # Additive model: Type III and Type II Wald coincide.
  expect_equal(
    unname(chi["ecog1"]),
    .wald_by_hand(stats::coef(cx), stats::vcov(cx), c("ecog1", "ecog2")),
    tolerance = 1e-8
  )
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial Wald chi-squared (Type III)")
  )
})

test_that("the note names the test in French", {
  skip_on_cran()
  skip_if_not_installed("survival")
  withr::local_options(spicy.language = "fr")
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  expect_identical(
    .pchi_legend(table_regression(cx, show_columns = c("b", "partial_chi2"))),
    nb("\u03C7\u00B2 = khi-deux partiel du rapport de vraisemblance (type II)")
  )
  expect_identical(
    .pchi_legend(table_regression(
      cx,
      vcov = "CR0",
      cluster = rep_len(1:20, nrow(d)),
      show_columns = c("b", "partial_chi2")
    )),
    nb("\u03C7\u00B2 = khi-deux partiel de Wald (type II)")
  )
})

test_that("inline() and tidy() read the test as for a glm", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  tbl <- table_regression(cx, show_columns = c("b", "partial_chi2"))
  expect_identical(
    inline(tbl, ecog, column = "{partial_chi2} ({partial_chi2_df})"),
    "13.77 (2)"
  )
  g <- stats::glm(
    status ~ age + ecog,
    data = transform(d, status = status - 1),
    family = binomial
  )
  tg <- broom::tidy(table_regression(g, show_columns = c("b", "partial_chi2")))
  tc <- broom::tidy(tbl)
  expect_identical(names(tc), names(tg))
  rows <- tc[tc$estimate_type == "partial_chi2", ]
  expect_gt(nrow(rows), 0L)
  expect_true(all(rows$test_type == "X2"))
  expect_equal(
    rows$p.value,
    stats::pchisq(rows$statistic, rows$df, lower.tail = FALSE)
  )
  lo <- table_regression(
    cx,
    show_columns = c("b", "partial_chi2"),
    output = "long"
  )
  expect_gt(sum(lo$estimate_type == "partial_chi2"), 0L)
})

test_that("partial_f and the variance-explained partials are refused", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("MASS")
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  expect_error(
    table_regression(cx, show_columns = c("b", "partial_f")),
    "Use `\"partial_chi2\"`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(cx, show_columns = c("b", "partial_f2")),
    "partial_chi2",
    class = "spicy_invalid_input"
  )
  po <- MASS::polr(
    Sat ~ Infl,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  expect_error(
    table_regression(po, show_columns = c("b", "partial_eta2")),
    "least-squares",
    class = "spicy_invalid_input"
  )
})

test_that("a refit that cannot be made leaves the cell empty, with a warning", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog + frailty(inst),
    data = d
  )
  # One warning for the model; no Wald test stands in for the likelihood
  # ratio.
  res <- .with_warnings(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  msg <- vapply(res$warnings, conditionMessage, character(1))
  expect_length(msg, 1L)
  expect_true(all(vapply(
    res$warnings,
    inherits,
    logical(1),
    "spicy_undefined_stat"
  )))
  expect_true(any(grepl("penalized term", msg, fixed = TRUE)))
  expect_length(.pchi_rows(res$value), 0L)
  # A refit that errors, through the refit helper itself.
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  cx$call$ties <- "no-such-method"
  res <- .ml_refit_without(cx, "ecog")
  expect_match(res$reason, "the refit without it failed")
})

test_that("glm under a robust variance: the robust Wald test, not the LR", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  g <- stats::glm(am ~ factor(cyl) + wt, data = mtcars, family = binomial)
  classical <- .pchi_rows(table_regression(
    g,
    show_columns = c("b", "partial_chi2")
  ))
  tbl <- table_regression(
    g,
    vcov = "HC1",
    show_columns = c("b", "partial_chi2")
  )
  robust <- .pchi_rows(tbl)
  expect_gt(length(robust), 0L)
  V <- sandwich::vcovHC(g, type = "HC1")
  cols <- c("factor(cyl)6", "factor(cyl)8")
  expect_equal(
    unname(robust["factor(cyl)6"]),
    .wald_by_hand(stats::coef(g), V, cols),
    tolerance = 1e-8
  )
  expect_false(isTRUE(all.equal(
    unname(robust["factor(cyl)6"]),
    unname(classical["factor(cyl)6"])
  )))
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial Wald chi-squared (Type II)")
  )
})

test_that("lm under a robust variance: partial_f is the Wald F of car::Anova", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  skip_if_not_installed("car")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  x <- broom::tidy(table_regression(
    l,
    vcov = "HC1",
    show_columns = c("b", "partial_f")
  ))
  x <- x[x$estimate_type == "partial_f", ]
  expect_gt(nrow(x), 0L)
  V <- sandwich::vcovHC(l, type = "HC1")
  ref <- suppressMessages(car::Anova(l, vcov. = V))
  expect_equal(
    x$estimate[x$term == "factor(cyl)6"],
    ref["factor(cyl)", "F"],
    tolerance = 1e-8
  )
  expect_equal(x$p.value[x$term == "wt"], ref["wt", "Pr(>F)"], tolerance = 1e-8)
  expect_equal(x$estimate[x$term == "wt"], 23.7634, tolerance = 1e-5)
})

# The definition of the partial F in the note of a table.
.f_legend <- function(tbl) {
  note <- attr(tbl, "note")
  rx <- paste0(nb("F = "), "[^;.", intToUtf8(160L), "]+")
  regmatches(note, gregexpr(rx, note))[[1L]]
}

# The Wald F rows of an lm table: statistic, both df and p.
.wald_f_rows <- function(tbl) {
  x <- broom::tidy(tbl)
  x[x$estimate_type == "partial_f", ]
}

test_that("the note names the Wald F under a robust variance only", {
  skip_on_cran()
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  expect_identical(
    .f_legend(table_regression(l, show_columns = c("b", "partial_f"))),
    nb("F = partial F statistic (Type II)")
  )
  expect_identical(
    .f_legend(table_regression(
      l,
      vcov = "HC1",
      show_columns = c("b", "partial_f")
    )),
    nb("F = partial Wald F statistic (Type II)")
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    .f_legend(table_regression(
      l,
      vcov = "HC1",
      show_columns = c("b", "partial_f")
    )),
    nb("F = statistique F partielle de Wald (type II)")
  )
})

test_that("the Wald F is tested on the df of the coefficients: residual", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  x <- .wald_f_rows(table_regression(
    l,
    vcov = "HC1",
    df = "residual",
    show_columns = c("b", "partial_f")
  ))
  expect_gt(nrow(x), 0L)
  expect_true(all(x$df.residual == 28))
  V <- sandwich::vcovHC(l, type = "HC1")
  f <- .wald_by_hand(stats::coef(l), V, c("factor(cyl)6", "factor(cyl)8")) / 2
  row <- x[x$term == "factor(cyl)6", ]
  expect_equal(row$estimate, f, tolerance = 1e-8)
  expect_equal(
    row$p.value,
    stats::pf(f, 2, 28, lower.tail = FALSE),
    tolerance = 1e-8
  )
})

test_that("the Wald F is tested on the df of the coefficients: clusters", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  cl <- rep(1:8, 4)
  x <- .wald_f_rows(table_regression(
    l,
    vcov = "CR1",
    cluster = cl,
    df = "clusters",
    show_columns = c("b", "partial_f")
  ))
  expect_gt(nrow(x), 0L)
  # G - 1 = 7, as the coefficient rows.
  expect_true(all(x$df.residual == 7))
  # CR1: the CR0 sandwich scaled by G / (G - 1), without (n - 1) / (n - k).
  V <- sandwich::vcovCL(l, cluster = cl, type = "HC0")
  f <- .wald_by_hand(stats::coef(l), V, c("factor(cyl)6", "factor(cyl)8")) / 2
  row <- x[x$term == "factor(cyl)6", ]
  expect_equal(row$estimate, f, tolerance = 1e-6)
  expect_equal(
    row$p.value,
    stats::pf(f, 2, 7, lower.tail = FALSE),
    tolerance = 1e-6
  )
})

test_that("the Wald F is tested on the df of the coefficients: Inf", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  x <- .wald_f_rows(table_regression(
    l,
    vcov = "HC1",
    df = Inf,
    show_columns = c("b", "partial_f")
  ))
  expect_gt(nrow(x), 0L)
  expect_true(all(is.infinite(x$df.residual)))
  V <- sandwich::vcovHC(l, type = "HC1")
  w <- .wald_by_hand(stats::coef(l), V, c("factor(cyl)6", "factor(cyl)8"))
  row <- x[x$term == "factor(cyl)6", ]
  expect_equal(row$estimate, w / 2, tolerance = 1e-8)
  expect_equal(
    row$p.value,
    stats::pchisq(w, 2, lower.tail = FALSE),
    tolerance = 1e-8
  )
})

test_that("the Wald chi-square keeps chi^2(q) whatever df", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  g <- stats::glm(am ~ factor(cyl) + wt, data = mtcars, family = binomial)
  cl <- rep(1:8, 4)
  tbl <- table_regression(
    g,
    vcov = "CR1",
    cluster = cl,
    df = "clusters",
    show_columns = c("b", "partial_chi2")
  )
  x <- broom::tidy(tbl)
  x <- x[x$estimate_type == "partial_chi2", ]
  expect_gt(nrow(x), 0L)
  expect_equal(
    x$p.value,
    stats::pchisq(x$statistic, x$df, lower.tail = FALSE)
  )
})

test_that("coxph with non-integer weights carries a robust variance: Wald", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  d$w <- rep_len(c(1, 2, 0.5), nrow(d))
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    weights = w
  )
  # survival computes the robust variance itself for such weights.
  expect_false(is.null(fit$naive.var))
  tbl <- table_regression(fit, show_columns = c("b", "partial_chi2"))
  chi <- .pchi_rows(tbl)
  expect_gt(length(chi), 0L)
  expect_equal(
    unname(chi["ecog1"]),
    .wald_by_hand(stats::coef(fit), stats::vcov(fit), c("ecog1", "ecog2")),
    tolerance = 1e-8
  )
  expect_identical(
    .pchi_legend(tbl),
    nb("\u03C7\u00B2 = partial Wald chi-squared (Type II)")
  )
})

# Contract: the pre-frame list of the classes that carry a term-level test
# (`.term_test_facts()`, R/regression_validate.R) and the capability that
# their frames declare (`supports$partial_effect_size`) agree, for the
# three classes of this lot and for the classes that inherit them but
# carry no test (design-based and rms fits). A class added on one side and
# forgotten on the other fails here.
test_that("the term-test list and the frames' supports agree", {
  skip_on_cran()
  ids <- c(
    "polr",
    "coxph",
    "coxph_strata",
    "coxph_cluster",
    "survreg",
    "survreg_strata",
    "survreg_robust",
    "tobit",
    "svyolr",
    "svycoxph",
    "cph",
    "cph_xy"
  )
  checked <- character(0)
  for (id in ids) {
    fx <- .CLASS_FIXTURES[[id]]
    # A named element gives a minimum version: the package is its name.
    pkgs <- unlist(fx$pkgs)
    nm <- names(pkgs) %||% rep("", length(pkgs))
    pkgs[nzchar(nm)] <- nm[nzchar(nm)]
    if (!all(vapply(pkgs, requireNamespace, logical(1), quietly = TRUE))) {
      next
    }
    fit <- .class_fixture(id)
    facts <- .term_test_facts(list(fit), list(fit))
    carries <- facts$carries_chi2 | facts$carries_f
    fr <- as_regression_frame(fit, model_id = "M1")
    expect_identical(
      isTRUE(fr$info$supports$partial_effect_size),
      carries,
      label = id
    )
    checked <- c(checked, id)
  }
  expect_true(all(c("polr", "coxph", "survreg", "tobit") %in% checked))
})

test_that("tobit: the likelihood ratio refits through AER::tobit()", {
  skip_on_cran()
  skip_if_not_installed("AER")
  fit <- AER::tobit(mpg ~ wt + hp, left = 15, data = mtcars)
  chi <- .pchi_rows(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  # The bound of the censoring is kept in the refit.
  f0 <- AER::tobit(mpg ~ hp, left = 15, data = mtcars)
  lr <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(f0)))
  expect_equal(unname(chi["wt"]), lr, tolerance = 1e-8)
})

# ---- lm under a clubSandwich matrix: the HTZ test -------------------------

.htz_fit <- function() {
  list(
    fit = stats::lm(mpg ~ factor(cyl) + wt, data = mtcars),
    cl = rep(1:8, 4)
  )
}

test_that("lm under CR2: partial_f is the HTZ test of clubSandwich::Wald_test()", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  h <- .htz_fit()
  tbl <- table_regression(
    h$fit,
    vcov = "CR2",
    cluster = h$cl,
    show_columns = c("b", "partial_f")
  )
  x <- .wald_f_rows(tbl)
  expect_gt(nrow(x), 0L)
  V <- clubSandwich::vcovCR(h$fit, cluster = h$cl, type = "CR2")
  ref <- clubSandwich::Wald_test(
    h$fit,
    constraints = clubSandwich::constrain_zero(c(
      "factor(cyl)6",
      "factor(cyl)8"
    )),
    vcov = V,
    test = "HTZ"
  )
  row <- x[x$term == "factor(cyl)6", ]
  expect_equal(row$estimate, ref$Fstat[1L], tolerance = 1e-8)
  expect_equal(row$df, ref$df_num[1L], tolerance = 1e-8)
  expect_equal(row$df.residual, ref$df_denom[1L], tolerance = 1e-8)
  expect_equal(row$p.value, ref$p_val[1L], tolerance = 1e-8)
  expect_equal(row$estimate, 9.182, tolerance = 1e-4)
  expect_identical(
    .f_legend(tbl),
    nb(paste0(
      "F = partial F statistic, approximate Hotelling's T\u00B2 test with ",
      "cluster-robust df (Type II)"
    ))
  )
  withr::local_options(spicy.language = "fr")
  expect_identical(
    .f_legend(table_regression(
      h$fit,
      vcov = "CR2",
      cluster = h$cl,
      show_columns = c("b", "partial_f")
    )),
    nb(paste0(
      "F = statistique F partielle, test du T\u00B2 de Hotelling ",
      "approch\u00E9 avec degr\u00E9s de libert\u00E9 robustes aux grappes ",
      "(type II)"
    ))
  )
})

test_that("HTZ on one df is the t test of the coefficient", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  h <- .htz_fit()
  x <- broom::tidy(table_regression(
    h$fit,
    vcov = "CR2",
    cluster = h$cl,
    show_columns = c("b", "partial_f")
  ))
  b <- x[x$estimate_type == "B" & x$term == "wt", ]
  f <- x[x$estimate_type == "partial_f" & x$term == "wt", ]
  expect_equal(nrow(b), 1L)
  expect_equal(nrow(f), 1L)
  expect_equal(f$estimate, b$statistic^2, tolerance = 1e-8)
  expect_equal(f$df.residual, b$df, tolerance = 1e-6)
  expect_equal(f$p.value, b$p.value, tolerance = 1e-6)
})

test_that("with df = 'clusters' the lm term is W / q on (q, G - 1)", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  h <- .htz_fit()
  x <- .wald_f_rows(table_regression(
    h$fit,
    vcov = "CR2",
    cluster = h$cl,
    df = "clusters",
    show_columns = c("b", "partial_f")
  ))
  expect_gt(nrow(x), 0L)
  V <- as.matrix(clubSandwich::vcovCR(h$fit, cluster = h$cl, type = "CR2"))
  w <- .wald_by_hand(
    stats::coef(h$fit),
    V,
    c("factor(cyl)6", "factor(cyl)8")
  )
  row <- x[x$term == "factor(cyl)6", ]
  expect_equal(row$estimate, w / 2, tolerance = 1e-6)
  expect_equal(row$df.residual, 7)
  expect_equal(
    row$p.value,
    stats::pf(w / 2, 2, 7, lower.tail = FALSE),
    tolerance = 1e-6
  )
})

test_that("an HTZ test that fails leaves the cell empty, with a warning", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  h <- .htz_fit()
  testthat::local_mocked_bindings(.htz_wald_test = function(...) NULL)
  warned <- list()
  tbl <- withCallingHandlers(
    table_regression(
      h$fit,
      vcov = "CR2",
      cluster = h$cl,
      show_columns = c("b", "partial_f")
    ),
    warning = function(w) {
      warned[[length(warned) + 1L]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  # One warning per term, each naming it; no fallback on the residual df.
  expect_length(warned, 2L)
  expect_true(all(vapply(warned, inherits, logical(1), "spicy_undefined_stat")))
  expect_match(
    conditionMessage(warned[[1L]]),
    "partial F of `factor(cyl)` in the model is not computed",
    fixed = TRUE
  )
  expect_equal(nrow(.wald_f_rows(tbl)), 0L)
  # In a table of several models, it names the model.
  w <- testthat::capture_warnings(table_regression(
    list(plain = h$fit, robust = h$fit),
    vcov = list("classical", "CR2"),
    cluster = list(NULL, h$cl),
    show_columns = c("b", "partial_f")
  ))
  expect_length(w, 2L)
  expect_match(w[[1L]], "partial F of `factor(cyl)` in robust", fixed = TRUE)
})

test_that("a failed Kenward-Roger F names its model in a table of several", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  testthat::local_mocked_bindings(.kr_f_test = function(...) list(p = NA_real_))
  fit <- lme4::lmer(Reaction ~ Days + (Days | Subject), lme4::sleepstudy)
  w <- testthat::capture_warnings(table_regression(
    list(A = fit, B = fit),
    vcov = "kenward-roger",
    show_columns = c("b", "partial_f")
  ))
  expect_length(w, 2L)
  expect_match(w[[1L]], "partial F of `Days` in A is not", fixed = TRUE)
  expect_match(w[[2L]], "partial F of `Days` in B is not", fixed = TRUE)
})

# ---- Review round: unreachable data, singular matrices, notes ---------------

test_that("a model fitted on a data frame local to a function: no error", {
  skip_on_cran()
  skip_if_not_installed("survival")
  # The formula is made out of the function, as in a script that fits a
  # list of formulas: its environment does not hold `dd`.
  ff <- survival::Surv(time, status) ~ age + ecog
  fit_local <- function(f, ...) {
    dd <- .pchi_lung()
    survival::coxph(f, data = dd, ...)
  }
  # The likelihood ratio needs the data again: empty cells, one warning
  # for the model, the table still made.
  res <- .with_warnings(table_regression(
    fit_local(ff),
    show_columns = c("b", "p", "partial_chi2")
  ))
  expect_s3_class(res$value, "spicy_regression_table")
  expect_length(res$warnings, 1L)
  expect_true(all(vapply(
    res$warnings,
    inherits,
    logical(1),
    "spicy_undefined_stat"
  )))
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "data of the model cannot be reached",
    fixed = TRUE
  )
  expect_length(.pchi_rows(res$value), 0L)
  # The Wald test reads the term map of the fit: its value is computed.
  cx <- fit_local(ff, robust = TRUE)
  chi <- .pchi_rows(table_regression(cx, show_columns = c("b", "partial_chi2")))
  expect_equal(
    unname(chi["ecog1"]),
    .wald_by_hand(stats::coef(cx), stats::vcov(cx), c("ecog1", "ecog2")),
    tolerance = 1e-8
  )
  # A survreg rebuilds its design from the data: one warning for the model.
  sv_local <- function(f) {
    dd <- .pchi_lung()
    survival::survreg(f, data = dd)
  }
  res <- .with_warnings(table_regression(
    sv_local(ff),
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_undefined_stat")
  expect_length(.pchi_rows(res$value), 0L)
})

test_that("the term map of a coxph is that of its design", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  cx <- survival::coxph(
    survival::Surv(time, status) ~ age * ecog + strata(sex) + factor(inst),
    data = d
  )
  x <- stats::model.matrix(cx)
  expect_identical(
    .coef_term_assign(cx),
    as.integer(attr(x, "assign")[match(names(stats::coef(cx)), colnames(x))])
  )
})

test_that("a robust matrix singular on a term: empty cell and a warning", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  # Two clusters: the cluster-robust matrix has rank 1, and the two
  # coefficients of factor(cyl) have no test. The one df of wt has one.
  cl <- rep(1:2, 16)
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  res <- .with_warnings(table_regression(
    l,
    vcov = "CR1S",
    cluster = cl,
    show_columns = c("b", "partial_f")
  ))
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "partial F of `factor(cyl)` in the model",
    fixed = TRUE
  )
  expect_identical(.wald_f_rows(res$value)$term, "wt")
  g <- stats::glm(am ~ factor(cyl) + wt, data = mtcars, family = binomial)
  res <- .with_warnings(table_regression(
    g,
    vcov = "CR1",
    cluster = cl,
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "partial chi-squared of `factor(cyl)` in the model",
    fixed = TRUE
  )
  expect_identical(names(.pchi_rows(res$value)), "wt")
})

test_that("models with different tests: one entry per test, its models named", {
  skip_on_cran()
  skip_if_not_installed("survival")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  # One test for every model: one bare definition.
  expect_match(
    .plain_note(table_regression(
      list(l, l),
      vcov = list("HC3", "HC3"),
      show_columns = c("b", "partial_f")
    )),
    "F = partial Wald F statistic (Type II).",
    fixed = TRUE
  )
  expect_match(
    .plain_note(table_regression(
      list(l, l),
      vcov = list("classical", "HC3"),
      show_columns = c("b", "partial_f")
    )),
    paste0(
      "F (Model 1) = partial F statistic (Type II); ",
      "F (Model 2) = partial Wald F statistic (Type II)."
    ),
    fixed = TRUE
  )
  expect_match(
    .plain_note(table_regression(
      list(l, l, l),
      vcov = list("classical", "HC3", "HC3"),
      show_columns = c("b", "partial_f")
    )),
    paste0(
      "F (Model 1) = partial F statistic (Type II); ",
      "F (Model 2, Model 3) = partial Wald F statistic (Type II)."
    ),
    fixed = TRUE
  )
  d <- .pchi_lung()
  cx <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  cxc <- survival::coxph(
    survival::Surv(time, status) ~ age + ecog,
    data = d,
    cluster = inst
  )
  expect_match(
    .plain_note(table_regression(
      list(cx, cxc),
      show_columns = c("b", "partial_chi2")
    )),
    paste0(
      "\u03C7\u00B2 (Model 1) = partial likelihood-ratio chi-squared (Type II); ",
      "\u03C7\u00B2 (Model 2) = partial Wald chi-squared (Type II); "
    ),
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  expect_match(
    .plain_note(table_regression(
      list(l, l, l),
      vcov = list("classical", "HC3", "HC3"),
      show_columns = c("b", "partial_f")
    )),
    paste0(
      "F (Mod\u00E8le 1) = statistique F partielle (type II) ; ",
      "F (Mod\u00E8le 2, Mod\u00E8le 3) = statistique F partielle de Wald (type II)."
    ),
    fixed = TRUE
  )
  expect_match(
    .plain_note(table_regression(
      list(cx, cxc, cx),
      show_columns = c("b", "partial_chi2")
    )),
    paste0(
      "\u03C7\u00B2 (Mod\u00E8le 1, Mod\u00E8le 3) = khi-deux partiel du rapport de ",
      "vraisemblance (type II) ; \u03C7\u00B2 (Mod\u00E8le 2) = khi-deux partiel de ",
      "Wald (type II) ; "
    ),
    fixed = TRUE
  )
})

test_that("Type II Wald with an interaction: survreg and polr against car", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("car")
  skip_if_not_installed("MASS")
  d <- .pchi_lung()
  # The fit's own robust variance.
  sv <- survival::survreg(
    survival::Surv(time, status) ~ age * ecog + sex,
    data = d,
    robust = TRUE
  )
  x <- broom::tidy(table_regression(sv, show_columns = c("b", "partial_chi2")))
  x <- x[x$estimate_type == "partial_chi2", ]
  ref <- car::Anova(sv, type = 2, test.statistic = "Wald")
  # One coefficient of each term: its row carries the test of the term.
  coef_of <- c(
    age = "age",
    ecog = "ecog1",
    sex = "sex",
    "age:ecog" = "age:ecog1"
  )
  for (term in names(coef_of)) {
    expect_equal(
      x$estimate[x$term == coef_of[[term]]],
      ref[term, "Chisq"],
      tolerance = 1e-6
    )
  }
  expect_equal(x$estimate[x$term == "ecog1"], 12.4953, tolerance = 1e-5)
  # polr under `vcov = "CR1"`: car has no Wald test for polr, its default
  # method (coefficients, design, `vcov.`) is the reference.
  hs <- MASS::housing
  cl <- rep(seq_len(nrow(hs)), hs$Freq)
  hs <- hs[cl, ]
  pl <- MASS::polr(Sat ~ Infl * Type + Cont, data = hs, Hess = TRUE)
  x <- broom::tidy(table_regression(
    pl,
    vcov = "CR1",
    cluster = cl,
    show_columns = c("b", "partial_chi2")
  ))
  x <- x[x$estimate_type == "partial_chi2", ]
  k <- seq_along(stats::coef(pl))
  V <- sandwich::vcovCL(pl, cluster = cl, type = "HC0")[k, k]
  anova_default <- utils::getS3method(
    "Anova",
    "default",
    envir = asNamespace("car")
  )
  ref <- anova_default(pl, type = 2, test.statistic = "Chisq", vcov. = V)
  coef_of <- c(
    Infl = "InflMedium",
    Type = "TypeApartment",
    Cont = "ContHigh",
    "Infl:Type" = "InflMedium:TypeApartment"
  )
  for (term in names(coef_of)) {
    expect_equal(
      x$estimate[x$term == coef_of[[term]]],
      ref[term, "Chisq"],
      tolerance = 1e-6
    )
  }
  expect_equal(x$estimate[x$term == "InflHigh"], 4.0104, tolerance = 1e-4)
})

# ---- The term tests through nested, p_adjust, stacked and tinytable --------

test_that("nested = TRUE: each model keeps its own Wald F", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  l1 <- stats::lm(mpg ~ wt, data = mtcars)
  l2 <- stats::lm(mpg ~ wt + factor(cyl), data = mtcars)
  tbl <- table_regression(
    list(l1, l2),
    nested = TRUE,
    vcov = "HC1",
    show_columns = c("b", "partial_f")
  )
  x <- .wald_f_rows(tbl)
  alone <- .wald_f_rows(table_regression(
    l2,
    vcov = "HC1",
    show_columns = c("b", "partial_f")
  ))
  f2 <- x$estimate[x$term == "factor(cyl)6"]
  expect_equal(f2, alone$estimate[alone$term == "factor(cyl)6"])
  expect_equal(f2, 8.173054, tolerance = 1e-6)
  V1 <- sandwich::vcovHC(l1, type = "HC1")
  expect_equal(
    x$estimate[x$term == "wt"][1L],
    .wald_by_hand(stats::coef(l1), V1, "wt"),
    tolerance = 1e-8
  )
  expect_match(
    .plain_note(tbl),
    "F = partial Wald F statistic (Type II).",
    fixed = TRUE
  )
})

test_that("p_adjust adjusts the HTZ rows, one test per term", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  h <- .htz_fit()
  raw <- .wald_f_rows(table_regression(
    h$fit,
    vcov = "CR2",
    cluster = h$cl,
    show_columns = c("b", "partial_f")
  ))
  adj <- .wald_f_rows(table_regression(
    h$fit,
    vcov = "CR2",
    cluster = h$cl,
    p_adjust = "holm",
    show_columns = c("b", "partial_f")
  ))
  p <- c(
    raw$p.value[raw$term == "wt"],
    raw$p.value[raw$term == "factor(cyl)6"]
  )
  expect_equal(
    c(
      adj$p.value[adj$term == "wt"],
      adj$p.value[adj$term == "factor(cyl)6"]
    ),
    stats::p.adjust(p, method = "holm"),
    tolerance = 1e-10
  )
  # The statistic and its df are those of the test, unchanged.
  expect_equal(adj$estimate, raw$estimate)
  expect_equal(adj$df.residual, raw$df.residual)
})

test_that("layout = 'stacked': each test after the panels it holds for", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  st <- table_regression(
    list(A = l, B = l),
    vcov = list("classical", "HC3"),
    layout = "stacked",
    show_columns = c("b", "partial_f")
  )
  expect_match(
    .plain_note(st),
    paste0(
      "F (A) = partial F statistic (Type II); ",
      "F (B) = partial Wald F statistic (Type II)."
    ),
    fixed = TRUE
  )
  # One test in every panel: one bare definition.
  st <- table_regression(
    list(A = l, B = l),
    vcov = "HC3",
    layout = "stacked",
    show_columns = c("b", "partial_f")
  )
  expect_match(
    .plain_note(st),
    "F = partial Wald F statistic (Type II).",
    fixed = TRUE
  )
})

test_that("the note of a tinytable names each test after its models", {
  skip_on_cran()
  skip_if_not_installed("tinytable")
  l <- stats::lm(mpg ~ factor(cyl) + wt, data = mtcars)
  tt <- table_regression(
    list(l, l),
    vcov = list("classical", "HC3"),
    show_columns = c("b", "partial_f"),
    output = "tinytable"
  )
  notes <- gsub("[\u00A0\u202F]", " ", unlist(tt@notes))
  expect_true(any(grepl(
    paste0(
      "F (Model 1) = partial F statistic (Type II); ",
      "F (Model 2) = partial Wald F statistic (Type II)."
    ),
    notes,
    fixed = TRUE
  )))
})

# ---- Audit round: df of the likelihood ratio, reference refit, notes -----

test_that("an aliased coefficient is not a df of the likelihood ratio", {
  skip_on_cran()
  skip_if_not_installed("survival")
  v <- survival::veteran
  v$k2 <- 2 * v$karno
  # karno and k2 are one column: without karno, k2 takes its place, and
  # the refit changes no estimable coefficient, for survreg as for coxph.
  for (fit in list(
    survival::survreg(
      survival::Surv(time, status) ~ trt + karno + k2 + age,
      data = v
    ),
    survival::coxph(
      survival::Surv(time, status) ~ trt + karno + k2 + age,
      data = v
    )
  )) {
    res <- .with_warnings(table_regression(
      fit,
      show_columns = c("b", "partial_chi2")
    ))
    msg <- vapply(res$warnings, conditionMessage, character(1))
    expect_true(any(grepl(
      "`karno` in the model is not computed: the refit without it changes no estimable coefficient",
      msg,
      fixed = TRUE
    )))
    expect_false("karno" %in% names(.pchi_rows(res$value)))
  }
  # An interaction with an empty cell (ph.ecog 3 x sex): 2 df, not 3.
  d <- survival::lung[!is.na(survival::lung$inst), ]
  fit <- survival::survreg(
    survival::Surv(time, status) ~ age + factor(ph.ecog) * sex,
    data = d
  )
  expect_true(anyNA(stats::coef(fit)))
  x <- broom::tidy(table_regression(fit, show_columns = c("b", "partial_chi2")))
  x <- x[x$estimate_type == "partial_chi2" & grepl(":", x$term), ]
  f0 <- survival::survreg(
    survival::Surv(time, status) ~ age + factor(ph.ecog) + sex,
    data = d
  )
  lr <- 2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(f0)))
  expect_equal(unique(x$df), 2)
  expect_equal(unique(x$estimate), lr, tolerance = 1e-8)
  expect_equal(
    unique(x$p.value),
    stats::pchisq(lr, 2, lower.tail = FALSE),
    tolerance = 1e-10
  )
})

test_that("the warnings of the model itself do not fail its refits", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  skip_if_not_installed("survival")
  # Non-integer weights: polr's start-up glm warns, for every refit.
  set.seed(4)
  h <- MASS::housing
  h$w <- h$Freq * stats::runif(nrow(h), 0.8, 1.2)
  fit <- suppressWarnings(MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = w,
    data = h,
    Hess = TRUE
  ))
  res <- .with_warnings(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 0L)
  chi <- .pchi_rows(res$value)
  by_hand <- function(f0) {
    f0 <- suppressWarnings(f0)
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(f0)))
  }
  expect_equal(
    unname(chi["InflHigh"]),
    by_hand(MASS::polr(Sat ~ Type + Cont, weights = w, data = h)),
    tolerance = 1e-6
  )
  expect_equal(
    unname(chi["TypeAtrium"]),
    by_hand(MASS::polr(Sat ~ Infl + Cont, weights = w, data = h)),
    tolerance = 1e-6
  )
  expect_equal(
    unname(chi["ContHigh"]),
    by_hand(MASS::polr(Sat ~ Infl + Type, weights = w, data = h)),
    tolerance = 1e-6
  )
  # An aliased column, which polr drops with a warning: removing lwt
  # changes nothing.
  b <- MASS::birthwt
  b$y <- cut(b$bwt, c(0, 2500, 3000, 6000))
  b$l2 <- 2 * b$lwt
  pl <- suppressWarnings(MASS::polr(
    y ~ age + lwt + l2 + smoke,
    data = b,
    Hess = TRUE
  ))
  res <- .with_warnings(table_regression(
    pl,
    show_columns = c("b", "partial_chi2")
  ))
  msg <- vapply(res$warnings, conditionMessage, character(1))
  expect_true(any(grepl("`lwt` in the model", msg, fixed = TRUE)))
  # The model's own warning (a rank-deficient design) does not fail the
  # refits of the other terms.
  expect_true(all(c("age", "smoke") %in% names(.pchi_rows(res$value))))
  # A monotone likelihood in one term: the other terms keep their ratio.
  v <- survival::veteran
  v$x <- as.integer(v$status == 0 & v$time > 200)
  v$x[1:3] <- 0
  cx <- suppressWarnings(survival::coxph(
    survival::Surv(time, status) ~ x + karno + trt,
    data = v
  ))
  res <- .with_warnings(table_regression(
    cx,
    show_columns = c("b", "partial_chi2")
  ))
  chi <- .pchi_rows(res$value)
  f0 <- suppressWarnings(survival::coxph(
    survival::Surv(time, status) ~ x + trt,
    data = v
  ))
  expect_equal(
    unname(chi["karno"]),
    2 * (as.numeric(stats::logLik(cx)) - as.numeric(stats::logLik(f0))),
    tolerance = 1e-6
  )
  expect_true("trt" %in% names(chi))
})

test_that("data changed after the fit: empty cells and one warning", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- stats::na.omit(survival::lung[, c(
    "time",
    "status",
    "age",
    "sex",
    "ph.ecog"
  )])
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex + ph.ecog,
    data = d
  )
  set.seed(1)
  d$ph.ecog <- sample(d$ph.ecog)
  res <- .with_warnings(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "no longer those it was fitted on",
    fixed = TRUE
  )
  expect_length(.pchi_rows(res$value), 0L)
})

test_that("a reduced refit that fails leaves its own cell empty", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  refit <- .ml_refit_without
  testthat::local_mocked_bindings(
    .ml_refit_without = function(fit, drop, ...) {
      if ("age" %in% drop) {
        list(reason = "the refit without it failed (mocked)")
      } else {
        refit(fit, drop, ...)
      }
    }
  )
  res <- .with_warnings(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 1L)
  expect_match(conditionMessage(res$warnings[[1L]]), "`age`", fixed = TRUE)
  chi <- .pchi_rows(res$value)
  expect_false("age" %in% names(chi))
  expect_equal(unname(chi["ecog1"]), 13.7689, tolerance = 1e-5)
})

test_that("a singular matrix says so under any variance; the note names the test", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  # HC3 with a level of one observation: a leverage of 1, and a variance
  # that is not finite. The table is refused before any term is tested
  # (.abort_hc_not_finite()); it was built with the cell of the term empty.
  d <- mtcars
  d$g <- factor(c("a", rep(c("b", "c"), length.out = 31)))
  l <- stats::lm(mpg ~ g + wt, data = d)
  expect_error(
    table_regression(l, vcov = "HC3", show_columns = c("b", "partial_f")),
    "has a leverage of 1",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
  # Every cell empty: the note still names the Wald test.
  g <- stats::glm(am ~ factor(cyl), data = mtcars, family = binomial)
  res <- .with_warnings(table_regression(
    g,
    vcov = "CR1",
    cluster = rep(1:2, 16),
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(.pchi_rows(res$value), 0L)
  expect_match(
    .plain_note(res$value),
    "partial Wald chi-squared (Type II)",
    fixed = TRUE
  )
  l2 <- stats::lm(mpg ~ factor(cyl), data = mtcars)
  res <- .with_warnings(table_regression(
    l2,
    vcov = "CR1S",
    cluster = rep(1:2, 16),
    show_columns = c("b", "partial_f")
  ))
  expect_equal(nrow(.wald_f_rows(res$value)), 0L)
  expect_match(
    .plain_note(res$value),
    "F = partial Wald F statistic (Type II)",
    fixed = TRUE
  )
  # Two clusters for two coefficients: the warning says the matrix is
  # singular on the term.
  msg <- vapply(res$warnings, conditionMessage, character(1))
  expect_true(any(grepl(
    "the variance matrix is singular on the coefficients of the term",
    msg,
    fixed = TRUE
  )))
})

test_that("a list of numbers in a warning is one number in its key", {
  skip_on_cran()
  # Two coefficients diverge in the model, one in a refit that keeps it.
  expect_identical(
    .ml_warning_key(
      "Loglik converged before variable  1,2 ; coefficient may be infinite. "
    ),
    .ml_warning_key(
      "Loglik converged before variable  2 ; coefficient may be infinite. "
    )
  )
  expect_identical(
    .ml_warning_key("variable 1, 2 and 10"),
    "variable # and #"
  )
})

test_that("a negative likelihood ratio leaves its cell empty, with a warning", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  fit <- survival::coxph(survival::Surv(time, status) ~ age + ecog, data = d)
  # A one-covariate fit on 30 rows: a log-likelihood far above the
  # model's, with fewer coefficients.
  better <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = d[seq_len(30L), ]
  )
  refit <- .ml_refit_without
  testthat::local_mocked_bindings(
    .ml_refit_without = function(fit, drop, ...) {
      if (identical(drop, "ecog")) {
        list(fit = better, warnings = character(0))
      } else {
        refit(fit, drop, ...)
      }
    }
  )
  res <- .with_warnings(table_regression(
    fit,
    show_columns = c("b", "partial_chi2")
  ))
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_undefined_stat")
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "`ecog` in the model is not computed: its likelihood ratio is negative",
    fixed = TRUE
  )
  chi <- .pchi_rows(res$value)
  expect_false(any(c("ecog1", "ecog2") %in% names(chi)))
  f0 <- survival::coxph(survival::Surv(time, status) ~ ecog, data = d)
  expect_equal(
    unname(chi["age"]),
    2 * (as.numeric(stats::logLik(fit)) - as.numeric(stats::logLik(f0))),
    tolerance = 1e-8
  )
})

test_that("polr has its own tolerance for the reference refit", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  h <- MASS::housing
  a <- MASS::polr(Sat ~ Infl * Type + Cont, weights = Freq, data = h)
  s <- c(stats::coef(a), a$zeta)
  set.seed(1)
  b <- MASS::polr(
    Sat ~ Infl * Type + Cont,
    weights = Freq,
    data = h,
    start = s * (1 + 1e-3 * stats::rnorm(length(s)))
  )
  # Two paths to the maximum of the same data: the same model.
  expect_null(.ml_reference_mismatch(a, b))
  expect_null(.ml_reference_mismatch(b, a))
  # BFGS stops short of the maximum: the gap (3.4e-8 here) is above the
  # 1e-9 of coxph and survreg.
  la <- as.numeric(stats::logLik(a))
  lb <- as.numeric(stats::logLik(b))
  expect_gt(abs(la - lb) / abs(la), 1e-9)
  # The same call on changed data is another model.
  h$Cont <- h$Cont[c(2:nrow(h), 1L)]
  c2 <- MASS::polr(Sat ~ Infl * Type + Cont, weights = Freq, data = h)
  expect_match(
    .ml_reference_mismatch(a, c2),
    "no longer those it was fitted on",
    fixed = TRUE
  )
})

test_that("starting values in the call are restricted to the coefficients kept", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("MASS")
  skip_if_not_installed("car")
  d <- .pchi_lung()
  f <- survival::Surv(time, status) ~ age + ecog
  pc <- c("b", "partial_chi2")
  no_warning <- function(fit) {
    res <- .with_warnings(table_regression(fit, show_columns = pc))
    expect_length(res$warnings, 0L)
    .pchi_rows(res$value)
  }
  cox0 <- survival::coxph(f, data = d)
  iv <- c(0.01, 0.3, 0.8)
  cox1 <- survival::coxph(f, data = d, init = iv)
  chi <- no_warning(cox1)
  expect_gt(length(chi), 0L)
  expect_equal(
    chi,
    .pchi_rows(table_regression(cox0, show_columns = pc)),
    tolerance = 1e-6
  )
  ref <- car::Anova(cox0, type = 2, test.statistic = "LR")
  expect_equal(unname(chi["ecog1"]), ref["ecog", "LR Chisq"], tolerance = 1e-6)
  # init given with the log-scale of a survreg.
  sr0 <- survival::survreg(f, data = d)
  sr1 <- survival::survreg(f, data = d, init = c(6, 0, -0.3, -0.7, -0.3))
  expect_equal(
    no_warning(sr1),
    .pchi_rows(table_regression(sr0, show_columns = pc)),
    tolerance = 1e-6
  )
  # polr: the thresholds follow the coefficients in `start`.
  hs <- MASS::housing
  st <- c(rep(0, 6L), -0.5, 0.7)
  p0 <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = hs,
    Hess = TRUE
  )
  p1 <- MASS::polr(
    Sat ~ Infl + Type + Cont,
    weights = Freq,
    data = hs,
    start = st,
    Hess = TRUE
  )
  chi_p <- no_warning(p1)
  expect_equal(
    chi_p,
    .pchi_rows(table_regression(p0, show_columns = pc)),
    tolerance = 1e-6
  )
  dr <- stats::drop1(p0, test = "Chisq")
  expect_equal(unname(chi_p["ContHigh"]), dr["Cont", "LRT"], tolerance = 1e-6)
})

test_that("starting values that cannot be restricted surely are left out", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .pchi_lung()
  f <- survival::Surv(time, status) ~ age + ecog
  fit <- survival::coxph(f, data = d, init = c(z = 0.01, y = 0.3, w = 0.8))
  env <- environment()
  cl <- stats::getCall(fit)
  # Names that are not those of the coefficients.
  expect_null(.ml_restrict_start(cl, fit, "age", env)$init)
  # A term that is not in the model.
  cl$init <- c(0.01, 0.3, 0.8)
  expect_null(.ml_restrict_start(cl, fit, "sex", env)$init)
  # Values that cannot be evaluated.
  cl$init <- quote(.spicy_no_such_object.)
  expect_null(.ml_restrict_start(cl, fit, "age", env)$init)
  # Named after the coefficients: restricted by position.
  cl$init <- c(age = 0.01, ecog1 = 0.3, ecog2 = 0.8)
  expect_identical(
    .ml_restrict_start(cl, fit, "age", env)$init,
    c(ecog1 = 0.3, ecog2 = 0.8)
  )
  # A call without starting values is left as it is.
  cl$init <- NULL
  expect_identical(.ml_restrict_start(cl, fit, "age", env), cl)
  expect_equal(
    .pchi_rows(table_regression(fit, show_columns = c("b", "partial_chi2"))),
    .pchi_rows(table_regression(
      survival::coxph(f, data = d),
      show_columns = c("b", "partial_chi2")
    )),
    tolerance = 1e-6
  )
})
