# Tests for table_regression() broom integration (Step 12 / Q8 / Q17).

mt <- mtcars
mt$cyl <- factor(mt$cyl)


# ============================================================================
# tidy.spicy_regression_table
# ============================================================================

test_that("tidy – returns broom-canonical column names", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)

  expected <- c(
    "model_id",
    "outcome",
    "term",
    "estimate_type",
    "estimate",
    "std.error",
    "conf.low",
    "conf.high",
    "statistic",
    "df",
    "p.value",
    "test_type",
    "is_intercept",
    "factor_term",
    "factor_level"
  )
  expect_true(all(expected %in% names(td)))
})

test_that("tidy – drops reference rows (no estimable values)", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)
  # cyl4 is the reference level – should not appear in tidy
  expect_false(any(td$term == "cyl4"))
  # But cyl6 and cyl8 should
  expect_true("cyl6" %in% td$term)
  expect_true("cyl8" %in% td$term)
})

test_that("tidy – drops singular coefs (NA estimates)", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)
  expect_false(any(is.na(td$estimate)))
})

test_that("tidy – multi-model: model_id distinguishes rows", {
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(Crude = m1, Adjusted = m2))
  td <- broom::tidy(out)
  expect_true(all(c("Crude", "Adjusted") %in% td$model_id))
  # Both models contribute a wt row
  wt_rows <- td[td$term == "wt", ]
  expect_equal(nrow(wt_rows), 2L)
  expect_setequal(wt_rows$model_id, c("Crude", "Adjusted"))
})

test_that("tidy – estimate values match the underlying lm fit", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)
  cf <- coef(fit)
  for (nm in names(cf)) {
    row <- td[td$term == nm & td$estimate_type == "B", ]
    expect_equal(row$estimate, unname(cf[nm]), tolerance = 1e-12)
  }
})

test_that("tidy – partial_eta2 rows have NA std.error and finite estimate", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit, show_columns = c("b", "partial_eta2"))
  td <- broom::tidy(out)
  pe <- td[td$estimate_type == "partial_eta2", ]
  expect_true(nrow(pe) > 0L)
  expect_true(all(is.na(pe$std.error)))
  expect_true(all(is.finite(pe$estimate)))
})

test_that("tidy – empty input → empty broom-shaped tibble", {
  # Construct a manually-empty spicy_regression_table
  empty <- structure(
    data.frame(Variable = character(0), stringsAsFactors = FALSE),
    title = NULL,
    note = NULL,
    spicy_long = NULL,
    spicy_fit_stats = NULL,
    class = c("spicy_regression_table", "spicy_table", "data.frame")
  )
  td <- broom::tidy(empty)
  expect_equal(nrow(td), 0L)
  expect_true(all(c("model_id", "term", "estimate", "p.value") %in% names(td)))
})


# ============================================================================
# glance.spicy_regression_table
# ============================================================================

test_that("glance – returns one row per model", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  g <- broom::glance(out)
  expect_equal(nrow(g), 1L)
})

test_that("glance – multi-model: one row per (model_id, outcome)", {
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(list(m1, m2))
  g <- broom::glance(out)
  expect_equal(nrow(g), 2L)
})

test_that("glance – broom-canonical column names", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  g <- broom::glance(out)
  expected <- c(
    "model_id",
    "outcome",
    "nobs",
    "r.squared",
    "adj.r.squared",
    "df.residual"
  )
  expect_true(all(expected %in% names(g)))
})

test_that("glance – r.squared / adj.r.squared match summary(fit)", {
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  g <- broom::glance(out)
  sm <- summary(fit)
  expect_equal(g$r.squared[1], sm$r.squared, tolerance = 1e-12)
  expect_equal(g$adj.r.squared[1], sm$adj.r.squared, tolerance = 1e-12)
})

test_that("glance – df.residual is numeric (not integer) – Satterthwaite-safe", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  g <- broom::glance(out)
  expect_type(g$df.residual, "double")
})

test_that("glance – logLik matches broom::glance() of lm and glm", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt + cyl, data = mt)
  m2 <- glm(am ~ wt, data = mt, family = binomial)
  g <- broom::glance(table_regression(list(m1, m2)))
  expect_equal(g$logLik[1], broom::glance(m1)$logLik, tolerance = 1e-12)
  expect_equal(g$logLik[2], broom::glance(m2)$logLik, tolerance = 1e-12)
  expect_equal(g$logLik, c(-73.3111639067323, -9.58804240372254))
  expect_identical(g$concordance, c(NA_real_, NA_real_))
  expect_identical(g$std.error.concordance, c(NA_real_, NA_real_))
})

test_that("glance – logLik is NA for a model without a likelihood", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- glm(am ~ wt, data = mt, family = quasibinomial)
  g <- broom::glance(table_regression(list(m1, m2)))
  expect_false(is.na(g$logLik[1]))
  expect_true(is.na(g$logLik[2]))
})

test_that("glance – a table saved before the columns existed gives NA", {
  skip_on_cran()
  x <- table_regression(list(lm(mpg ~ wt, data = mt), lm(mpg ~ hp, data = mt)))
  fs <- attr(x, "spicy_fit_stats")
  expect_true(all(c("log_lik", "concordance", "concordance_se") %in% names(fs)))
  attr(x, "spicy_fit_stats") <- fs[
    setdiff(names(fs), c("log_lik", "concordance", "concordance_se"))
  ]
  g <- broom::glance(x)
  expect_identical(g$logLik, c(NA_real_, NA_real_))
  expect_identical(g$concordance, c(NA_real_, NA_real_))
  expect_identical(g$std.error.concordance, c(NA_real_, NA_real_))
  expect_equal(g$nobs, c(32L, 32L))
})

test_that("glance – logLik matches stats::logLik() of lmer and polr", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("numDeriv")
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  m2 <- MASS::polr(factor(gear) ~ wt, data = mtcars, Hess = TRUE)
  g1 <- suppressMessages(broom::glance(table_regression(m1)))
  g2 <- broom::glance(table_regression(m2))
  expect_equal(g1$logLik, as.numeric(stats::logLik(m1)), tolerance = 1e-12)
  expect_equal(g2$logLik, as.numeric(stats::logLik(m2)), tolerance = 1e-12)
})

test_that("glance – a Cox model gives broom's logLik, concordance and its SE", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
  g <- broom::glance(table_regression(list(fit, lm(age ~ sex, survival::lung))))
  ref <- broom::glance(fit)
  expect_equal(g$logLik[1], ref$logLik, tolerance = 1e-12)
  expect_equal(g$concordance[1], unname(ref$concordance), tolerance = 1e-12)
  expect_equal(
    g$std.error.concordance[1],
    unname(ref$std.error.concordance),
    tolerance = 1e-12
  )
  expect_equal(g$concordance[1], 0.602853002897971)
  expect_equal(g$std.error.concordance[1], 0.0254986777697303)
  # The model next to it has no concordance.
  expect_true(is.na(g$concordance[2]))
  expect_true(is.na(g$std.error.concordance[2]))
})

test_that("glance – a svycoxph model gives the concordance of the fit", {
  skip_on_cran()
  skip_if_not_installed("survey")
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$w <- 1 + (seq_len(nrow(lung)) %% 3)
  des <- survey::svydesign(ids = ~1, weights = ~w, data = lung)
  fit <- survey::svycoxph(
    survival::Surv(time, status) ~ age + sex,
    design = des
  )
  g <- broom::glance(table_regression(fit))
  expect_equal(
    g$concordance,
    unname(fit$concordance["concordance"]),
    tolerance = 1e-12
  )
  expect_equal(
    g$std.error.concordance,
    unname(fit$concordance["std"]),
    tolerance = 1e-12
  )
  expect_true(is.na(g$logLik))
})


# ============================================================================
# as.data.frame / as_tibble
# ============================================================================

test_that("as.data.frame – strips spicy classes, keeps the note alone", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  df <- as.data.frame(out)
  expect_identical(class(df), "data.frame")
  expect_match(attr(df, "note"), "^Note\\.")
  expect_identical(attr(df, "note"), attr(out, "note"))
  # The title stays with the printed table.
  expect_type(attr(out, "title"), "character")
  expect_null(attr(df, "title"))
})

test_that("as.data.frame – the printed rows, with their numbers", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  df <- as.data.frame(out)
  body <- as_structured(out)$body
  # One row per printed row, in the printed order.
  expect_identical(nrow(df), nrow(out))
  expect_identical(nrow(df), nrow(body))
  expect_identical(
    names(df),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "B",
      "SE",
      "95% CI LL",
      "95% CI UL",
      "p"
    )
  )
  expect_identical(df$variable, c("(Intercept)", "wt", "nobs", "r2", "adj_r2"))
  expect_identical(df$.row_role, body$.row_role)
  # The labels are the printed stubs; the cells are numbers.
  expect_identical(df$label, trimws(out$Variable))
  expect_type(df$B, "double")
  expect_identical(df$B, body$B)
  expect_equal(df$B[1:2], unname(coef(fit)), tolerance = 1e-12)
  ci <- unname(confint(fit))
  expect_equal(df[["95% CI LL"]][1:2], ci[, 1], tolerance = 1e-12)
  expect_equal(df[["95% CI UL"]][1:2], ci[, 2], tolerance = 1e-12)
  expect_equal(df$B[df$variable == "nobs"], 32)
  # A label given to a term is the `label` of its row; `variable` keeps
  # the term.
  dl <- as.data.frame(table_regression(fit, labels = c(wt = "Weight")))
  expect_identical(dl$label[dl$variable == "wt"], "Weight")
})

test_that("as.data.frame – carries no internal or rendering attribute", {
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  df <- as.data.frame(out)
  expect_null(attr(df, "spicy_long"))
  expect_null(attr(df, "spicy_fit_stats"))
  # The rendering attributes stay with the printed table: the data frame
  # carries the note alone.
  expect_false(is.null(attr(out, "col_spec")))
  expect_null(attr(df, "col_spec"))
  expect_null(attr(df, "structured"))
  expect_setequal(
    names(attributes(df)),
    c("names", "row.names", "class", "note")
  )
})

test_that("as_tibble – returns tbl_df", {
  skip_if_not_installed("tibble")
  fit <- lm(mpg ~ wt, data = mt)
  out <- table_regression(fit)
  tb <- tibble::as_tibble(out)
  expect_s3_class(tb, "tbl_df")
})


# ============================================================================
# Round-trip identity: tidy + glance preserve the analytic content
# ============================================================================

# ============================================================================
# Phase 3 matrix – critic:pkgrd-broom-columns-stabilising and
# critic:pkgrd-broom-df-types (lot T4)
# ============================================================================

test_that("tidy/glance column sets are frozen (stabilizing contract)", {
  # expect_identical on the FULL name vector: any silent rename,
  # removal, or reorder of an existing column is a contract break
  # (?spicy, section 'broom output shape'). Adding optional new
  # columns is allowed -- append them HERE with a NEWS entry.
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_identical(
    names(broom::tidy(out)),
    c(
      "model_id",
      "outcome",
      "outcome_level",
      "term",
      "estimate_type",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "test_type",
      "is_intercept",
      "factor_term",
      "factor_level",
      "partial_type",
      "exponentiated"
    )
  )
  expect_identical(
    names(broom::glance(out)),
    c(
      "model_id",
      "outcome",
      "nobs",
      "weighted_nobs",
      "r.squared",
      "adj.r.squared",
      "omega2",
      "sigma",
      "rmse",
      "f2",
      "AIC",
      "AICc",
      "BIC",
      "deviance",
      "df.residual",
      "logLik",
      "concordance",
      "std.error.concordance",
      "nevent",
      "r.squared.robust",
      "adj.r.squared.robust",
      "pseudo.r.squared.mcfadden",
      "pseudo.r.squared.nagelkerke",
      "pseudo.r.squared.tjur",
      "pseudo.r.squared.ferrari",
      "r.squared.deviance",
      "within.r.squared",
      "between.r.squared",
      "overall.r.squared",
      "r.squared.marginal",
      "r.squared.conditional",
      "r.squared.bayes",
      "icc",
      "theta",
      "alpha",
      "delta",
      "phi",
      "nu",
      "scale",
      "max.cluster.size",
      "n.outliers",
      "QIC",
      "QICu",
      "eff.p",
      "elpd_loo",
      "looic",
      "waic"
    )
  )
})

test_that("tidy df is numeric double and carries fractional Satterthwaite df verbatim", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  fit <- lm(mpg ~ wt, data = mtcars)
  # Classical: double-typed even when the values are whole numbers.
  td0 <- broom::tidy(table_regression(fit))
  expect_type(td0$df, "double")
  # CR2: the per-coefficient Satterthwaite df must arrive verbatim in
  # tidy() -- fractional, matching clubSandwich::coef_test().
  out <- table_regression(fit, vcov = "CR2", cluster = mtcars$cyl)
  td <- broom::tidy(out)
  ct <- clubSandwich::coef_test(fit, vcov = "CR2", cluster = mtcars$cyl)
  expect_type(td$df, "double")
  for (nm in c("(Intercept)", "wt")) {
    expect_equal(
      td$df[td$term == nm],
      ct$df_Satt[ct$Coef == nm],
      tolerance = 1e-8
    )
  }
  expect_false(all(td$df == round(td$df)))
  # glance keeps df.residual double alongside.
  expect_type(broom::glance(out)$df.residual, "double")
})


test_that("tidy ⇄ raw long: per-coef estimates round-trip", {
  skip_on_cran()
  fit <- lm(mpg ~ wt + cyl + am, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)
  raw <- table_regression(fit, output = "long")
  # Each B-row in tidy must match the corresponding raw entry
  n_checked <- 0L
  for (i in seq_len(nrow(td))) {
    if (td$estimate_type[i] != "B") {
      next
    }
    raw_row <- raw[
      raw$term == td$term[i] & raw$estimate_type == "B",
      ,
      drop = FALSE
    ]
    expect_equal(td$estimate[i], raw_row$estimate, tolerance = 1e-12)
    expect_equal(td$std.error[i], raw_row$std.error, tolerance = 1e-12)
    n_checked <- n_checked + 1L
  }
  # A tidy frame with no B rows at all would make every iteration skip.
  expect_oracle_covered(n_checked)
})


# ============================================================================
# Phase 3 matrix – rd-methods: broom / data.frame method promises
# ============================================================================

test_that("tidy / glance – extra dots are ignored (broom-generic compat)", {
  # rd-methods:tidy-glance-dots-ignored
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_identical(
    broom::tidy(out),
    broom::tidy(out, conf.int = FALSE, foo = 1)
  )
  expect_identical(broom::glance(out), broom::glance(out, bar = 2))
})

test_that("tidy – exact documented column vector and tbl_df return", {
  # rd-methods:tidy-column-contract
  # rd-methods:tidy-glance-return-type (tibble sits in Imports, so the
  # documented tbl_df branch is the only reachable one)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  td <- broom::tidy(out)
  expect_identical(
    names(td),
    c(
      "model_id",
      "outcome",
      "outcome_level",
      "term",
      "estimate_type",
      "estimate",
      "std.error",
      "conf.low",
      "conf.high",
      "statistic",
      "df",
      "df.residual",
      "p.value",
      "test_type",
      "is_intercept",
      "factor_term",
      "factor_level",
      "partial_type",
      "exponentiated"
    )
  )
  expect_s3_class(td, "tbl_df")
  expect_s3_class(broom::glance(out), "tbl_df")
})

test_that("glance – exact documented column vector on a fitted model", {
  # rd-methods:glance-column-contract (the empty branch is pinned in
  # test-cov-regression_broom.R; this pins the fitted-model branch)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  gl <- broom::glance(table_regression(fit))
  expect_identical(
    names(gl),
    c(
      "model_id",
      "outcome",
      "nobs",
      "weighted_nobs",
      "r.squared",
      "adj.r.squared",
      "omega2",
      "sigma",
      "rmse",
      "f2",
      "AIC",
      "AICc",
      "BIC",
      "deviance",
      "df.residual",
      "logLik",
      "concordance",
      "std.error.concordance",
      "nevent",
      "r.squared.robust",
      "adj.r.squared.robust",
      "pseudo.r.squared.mcfadden",
      "pseudo.r.squared.nagelkerke",
      "pseudo.r.squared.tjur",
      "pseudo.r.squared.ferrari",
      "r.squared.deviance",
      "within.r.squared",
      "between.r.squared",
      "overall.r.squared",
      "r.squared.marginal",
      "r.squared.conditional",
      "r.squared.bayes",
      "icc",
      "theta",
      "alpha",
      "delta",
      "phi",
      "nu",
      "scale",
      "max.cluster.size",
      "n.outliers",
      "QIC",
      "QICu",
      "eff.p",
      "elpd_loo",
      "looic",
      "waic"
    )
  )
})

test_that("tidy – a truly aliased coefficient is dropped (no NA estimates)", {
  # rd-methods:tidy-drops-reference-and-singular (aliased half; the
  # reference half is pinned in "tidy – drops reference rows" above)
  mt2 <- mt
  mt2$wt2 <- mt2$wt * 2
  fal <- lm(mpg ~ wt + wt2 + cyl, data = mt2)
  expect_true(anyNA(coef(fal))) # wt2 is aliased by construction
  td <- broom::tidy(table_regression(fal))
  expect_false("wt2" %in% td$term)
  expect_false(any(is.na(td$estimate)))
})

test_that("tidy – estimate_type stays in the documented domain", {
  skip_on_cran()
  # rd-methods:tidy-estimate-type-domain
  skip_if_not_installed("marginaleffects")
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(
    fit,
    standardized = "refit",
    show_columns = c(
      "b",
      "beta",
      "ame",
      "partial_f2",
      "partial_eta2",
      "partial_omega2"
    )
  )
  td <- broom::tidy(out)
  domain <- c(
    "B",
    "beta",
    "ame",
    "partial_f2",
    "partial_eta2",
    "partial_omega2"
  )
  expect_true(all(td$estimate_type %in% domain))
  # Every documented value is exercised, so the domain check bites.
  expect_setequal(unique(td$estimate_type), domain)
})

test_that("tidy – one row per (model_id, term, estimate_type, outcome_level)", {
  skip_on_cran()
  # rd-methods:tidy-row-grain
  skip_if_not_installed("marginaleffects")
  m1 <- lm(mpg ~ wt + cyl, data = mt)
  m2 <- lm(mpg ~ wt, data = mt)
  out <- table_regression(
    list(A = m1, B = m2),
    standardized = "refit",
    show_columns = c("b", "beta", "ame", "p")
  )
  td <- broom::tidy(out)
  keys <- td[, c("model_id", "term", "estimate_type", "outcome_level")]
  expect_false(any(duplicated(keys)))
  expect_gt(nrow(td), 6L)
})

test_that("tidy: the rows of a category have the outcome of their model", {
  skip_on_cran()
  # `cf$outcome` of a frame without that column read `outcome_level`.
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("MASS")
  skip_if_not_installed("nnet")
  d <- transform(mt, gear = factor(gear, ordered = TRUE))
  fits <- list(
    nnet::multinom(gear ~ wt, data = d, trace = FALSE),
    MASS::polr(gear ~ wt, data = d, Hess = TRUE)
  )
  for (fit in fits) {
    columns <- c("b", "ame")
    td <- broom::tidy(table_regression(fit, show_columns = columns))
    long <- table_regression(fit, show_columns = columns, output = "long")
    expect_setequal(stats::na.omit(td$outcome_level), levels(d$gear))
    expect_identical(unique(td$outcome), "gear")
    expect_identical(unique(long$outcome), "gear")
  }
})

test_that("tidy and the long output say which rows are exponentiated", {
  skip_on_cran()
  # The column closes both data frames; TRUE on the B rows of an
  # exponentiated fit, FALSE on its AME rows, on a linear model beside it,
  # and on every row when nothing is exponentiated.
  g <- glm(am ~ wt + hp, data = mt, family = binomial)
  f <- lm(mpg ~ wt, data = mt)
  tbl <- table_regression(
    list(g, f),
    exponentiate = TRUE,
    show_columns = c("b", "ci", "p", "ame", "ame_p")
  )
  td <- broom::tidy(tbl)
  expect_identical(utils::tail(names(td), 1L), "exponentiated")
  expect_type(td$exponentiated, "logical")
  expect_identical(
    td$exponentiated,
    td$model_id == "M1" & td$estimate_type == "B"
  )
  expect_equal(
    td$estimate[
      td$model_id == "M1" & td$term == "wt" & td$estimate_type == "B"
    ],
    exp(unname(stats::coef(g)[["wt"]]))
  )
  lo <- table_regression(list(g, f), exponentiate = TRUE, output = "long")
  expect_identical(utils::tail(names(lo), 1L), "exponentiated")
  # The reference rows of the long output are not exponentiated.
  expect_identical(
    lo$exponentiated,
    lo$model_id == "M1" & !lo$is_reference
  )
  expect_false(any(broom::tidy(table_regression(g))$exponentiated))
})

test_that("cut-points stay on their scale, flagged as such", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  d <- mt
  d$gear_o <- factor(d$gear, ordered = TRUE)
  fit <- MASS::polr(gear_o ~ wt, data = d, Hess = TRUE)
  td <- broom::tidy(table_regression(fit, exponentiate = TRUE))
  thr <- grepl("|", td$term, fixed = TRUE)
  expect_true(any(thr))
  expect_false(any(td$exponentiated[thr]))
  expect_true(all(td$exponentiated[td$term == "wt"]))
})

test_that("a component block is flagged by its own exponentiation", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  set.seed(7)
  d <- data.frame(x = rnorm(200))
  d$zcnt <- ifelse(runif(200) < 0.3, 0L, rpois(200, exp(0.5 + 0.3 * d$x)))
  fit <- pscl::zeroinfl(zcnt ~ x | x, data = d)
  td <- broom::tidy(table_regression(fit, exponentiate = TRUE))
  zero <- grepl("::", td$term, fixed = TRUE)
  expect_true(any(zero))
  # The zero part is a logit: odds ratios, exponentiated too.
  expect_true(all(td$exponentiated))
  td0 <- broom::tidy(table_regression(fit))
  expect_false(any(td0$exponentiated))
})

test_that("as.data.frame – row.names and optional are ignored", {
  # rd-methods:asdf-rownames-optional-ignored
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  expect_identical(
    as.data.frame(out),
    as.data.frame(
      out,
      row.names = letters[seq_len(nrow(out))],
      optional = TRUE
    )
  )
})

test_that("as_tibble – keeps the note and the data.frame cells", {
  # rd-methods:asdf-preserves-title-note (as_tibble half): the note
  # travels, the title stays with the printed table.
  # rd-methods:astibble-returns-tbldf (cell-equality half)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  out <- table_regression(fit)
  tb <- tibble::as_tibble(out)
  expect_s3_class(tb, "tbl_df")
  expect_type(attr(out, "note"), "character")
  expect_identical(attr(tb, "note"), attr(out, "note"))
  expect_null(attr(tb, "title"))
  strip <- function(d) {
    attributes(d) <- attributes(d)[c("names", "row.names", "class")]
    class(d) <- "data.frame"
    d
  }
  expect_identical(strip(as.data.frame(tb)), strip(as.data.frame(out)))
})

test_that("as.data.frame equals output = 'data.frame' cell-for-cell", {
  # rd-methods:asdf-roundtrip-output-dataframe (content contract; the
  # strict attribute-identity half is the test below)
  fit <- lm(mpg ~ wt + cyl, data = mt)
  d1 <- as.data.frame(table_regression(fit))
  d2 <- table_regression(fit, output = "data.frame")
  expect_identical(class(d1), "data.frame")
  expect_identical(class(d2), "data.frame")
  strip <- function(d) {
    attributes(d) <- attributes(d)[c("names", "row.names", "class")]
    class(d) <- "data.frame"
    d
  }
  expect_identical(strip(d1), strip(d2))
  # Both carry the note, neither the title.
  expect_type(attr(d2, "note"), "character")
  expect_identical(attr(d1, "note"), attr(d2, "note"))
  expect_null(attr(d1, "title"))
  expect_null(attr(d2, "title"))
})

test_that("as.data.frame and output = 'data.frame' are attribute-identical", {
  skip_on_cran()
  # rd-methods:asdf-roundtrip-output-dataframe (strict half): the Rd
  # Details say the two paths return identical objects, attributes
  # included: the note alone, no provenance (model_ids / outcome) nor
  # rendering attribute (col_spec, structured, ...).
  fit <- lm(mpg ~ wt + cyl, data = mt)
  d1 <- as.data.frame(table_regression(fit))
  d2 <- table_regression(fit, output = "data.frame")
  expect_identical(d1, d2)
  expect_setequal(
    names(attributes(d2)),
    c("names", "row.names", "class", "note")
  )
  # Multi-model path too: each column name starts with its model's label.
  fit2 <- lm(mpg ~ wt + hp, data = mt)
  e1 <- as.data.frame(table_regression(list(A = fit, B = fit2)))
  e2 <- table_regression(list(A = fit, B = fit2), output = "data.frame")
  expect_identical(e1, e2)
  expect_null(attr(e1, "model_ids"))
  expect_identical(
    names(e1),
    c(
      "variable",
      "label",
      "level",
      ".row_role",
      "A: B",
      "A: SE",
      "A: p",
      "B: B",
      "B: SE",
      "B: p"
    )
  )
  expect_equal(
    e1[["B: B"]][e1$variable == "hp"],
    unname(coef(fit2)["hp"]),
    tolerance = 1e-12
  )
  # A term a model does not hold is NA under that model.
  expect_true(is.na(e1[["A: B"]][e1$variable == "hp"]))
})


test_that("glance – every statistic a row can show, under broom's names", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("lme4")
  # Columns after those of 0.14.1, in a fixed order.
  g0 <- broom::glance(table_regression(lm(mpg ~ wt, data = mt)))
  expect_identical(
    names(g0)[19:47],
    c(
      "nevent",
      "r.squared.robust",
      "adj.r.squared.robust",
      "pseudo.r.squared.mcfadden",
      "pseudo.r.squared.nagelkerke",
      "pseudo.r.squared.tjur",
      "pseudo.r.squared.ferrari",
      "r.squared.deviance",
      "within.r.squared",
      "between.r.squared",
      "overall.r.squared",
      "r.squared.marginal",
      "r.squared.conditional",
      "r.squared.bayes",
      "icc",
      "theta",
      "alpha",
      "delta",
      "phi",
      "nu",
      "scale",
      "max.cluster.size",
      "n.outliers",
      "QIC",
      "QICu",
      "eff.p",
      "elpd_loo",
      "looic",
      "waic"
    )
  )
  expect_identical(names(spicy:::empty_glance()), names(g0))
  # The events of a Cox model, as broom's glance.coxph() counts them.
  cx <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = survival::lung
  )
  expect_equal(
    broom::glance(table_regression(cx))$nevent,
    broom::glance(cx)$nevent
  )
  # The pseudo-R2 of a logistic glm, as the table prints them.
  lg <- glm(am ~ wt, data = mt, family = binomial)
  tb <- table_regression(
    lg,
    show_fit_stats = c(
      "pseudo_r2_tjur",
      "pseudo_r2_mcfadden",
      "pseudo_r2_nagelkerke"
    )
  )
  g <- broom::glance(tb)
  fs <- attr(tb, "spicy_fit_stats")
  p <- stats::fitted(lg)
  expect_equal(
    g$pseudo.r.squared.tjur,
    mean(p[mt$am == 1]) - mean(p[mt$am == 0]),
    tolerance = 1e-10
  )
  expect_equal(
    g$pseudo.r.squared.mcfadden,
    1 - lg$deviance / lg$null.deviance,
    tolerance = 1e-10
  )
  expect_equal(g$pseudo.r.squared.nagelkerke, fs$pseudo_r2_nagelkerke)
  # A mixed model: ICC, Nakagawa's R2 and the groups of each factor.
  d <- lme4::sleepstudy
  d$g2 <- factor(rep_len(1:5, nrow(d)))
  # A real g2 effect keeps the fit off the boundary.
  d$Reaction <- d$Reaction + c(-30, -15, 0, 15, 30)[d$g2]
  m1 <- lme4::lmer(Reaction ~ Days + (1 | Subject) + (1 | g2), d)
  m2 <- lme4::lmer(Reaction ~ Days + (1 | Subject), d)
  tb <- suppressMessages(table_regression(
    list(m1, m2),
    show_fit_stats = c(
      "nobs",
      "n_groups",
      "icc",
      "r2_marginal",
      "r2_conditional"
    )
  ))
  g <- broom::glance(tb)
  fs <- attr(tb, "spicy_fit_stats")
  expect_equal(g$n.groups.Subject, c(18, 18))
  expect_equal(g$n.groups.g2, c(5, NA))
  expect_equal(g$icc, fs$icc)
  expect_equal(g$r.squared.marginal, fs$r2_marginal)
  expect_equal(g$r.squared.conditional, fs$r2_conditional)
  expect_false(anyNA(g$r.squared.marginal))
})

test_that("glance – a nested table adds its change statistics", {
  skip_on_cran()
  m1 <- lm(mpg ~ wt, data = mt)
  m2 <- lm(mpg ~ wt + hp, data = mt)
  g <- broom::glance(table_regression(list(m1, m2), nested = TRUE))
  a <- stats::anova(m1, m2)
  expect_equal(g$F.change, c(NA, a$F[2L]), tolerance = 1e-10)
  expect_equal(g$p.value.change, c(NA, a$`Pr(>F)`[2L]), tolerance = 1e-10)
  expect_equal(g$df1.change, c(NA, 1))
  expect_equal(g$df2.change, c(NA, a$Res.Df[2L]))
  expect_equal(
    g$r.squared.change,
    c(NA, summary(m2)$r.squared - summary(m1)$r.squared),
    tolerance = 1e-10
  )
  expect_equal(g$AIC.change, c(NA, AIC(m2) - AIC(m1)), tolerance = 1e-10)
  # Absent without `nested`.
  expect_false(
    "F.change" %in% names(broom::glance(table_regression(list(m1, m2))))
  )
})

test_that("a table cut after it was built is printed, and refused elsewhere", {
  skip_on_cran()
  d <- mtcars
  d$cyl <- factor(d$cyl)
  fit <- lm(mpg ~ cyl + wt, data = d)
  tbl <- table_regression(list(A = fit, B = lm(mpg ~ cyl, data = d)))
  readers <- list(
    tidy = broom::tidy,
    as.data.frame = as.data.frame,
    as_tibble = tibble::as_tibble,
    as_structured = as_structured,
    inline = function(x) inline(x, "wt", model = "A")
  )
  if (requireNamespace("ggplot2", quietly = TRUE)) {
    readers$autoplot <- function(x) ggplot2::autoplot(x)$data
  }
  # Every row kept: nothing changes.
  whole <- tbl[seq_len(nrow(tbl)), ]
  for (fun in names(readers)) {
    expect_equal(readers[[fun]](whole), readers[[fun]](tbl), info = fun)
  }
  expect_identical(capture.output(print(whole)), capture.output(print(tbl)))
  # Rows removed, by `[`, head() or a verb that numbers them anew, or
  # reordered.
  renumbered <- tbl[2:5, ]
  row.names(renumbered) <- NULL
  cuts <- list(
    tbl[1:3, ],
    utils::head(tbl, 4L),
    renumbered,
    tbl[9:1, ],
    dplyr::arrange(tbl, Variable)
  )
  for (cut in cuts) {
    for (fun in names(readers)) {
      expect_error(
        readers[[fun]](cut),
        paste0("`", fun, "()` needs the whole regression table"),
        fixed = TRUE,
        class = "spicy_invalid_input"
      )
    }
    expect_error(
      table_stack(whole = tbl, cut = cut),
      "Table 2 was modified after it was built",
      class = "spicy_invalid_input"
    )
    # The fit statistics describe the models, not the rows.
    expect_equal(broom::glance(cut), broom::glance(tbl))
  }
  # The console shows the rows kept.
  out <- capture.output(print(tbl[c(1L, 6:9), ]))
  expect_true(any(grepl("(Intercept)", out, fixed = TRUE)))
  expect_false(any(grepl("cyl", out, fixed = TRUE)))
  # The rule stays above the fit statistics, also when dplyr numbers the
  # rows anew; a table without them, without rows before them or in another
  # order has none.
  rule <- grep("\u254c", out)
  expect_length(rule, 1L)
  expect_match(out[rule + 1L], "^ n ")
  out <- capture.output(print(dplyr::filter(tbl, Variable != "wt")))
  rule <- grep("\u254c", out)
  expect_length(rule, 1L)
  expect_match(out[rule + 1L], "^ n ")
  for (cut in list(tbl[1:6, ], tbl[7:9, ], dplyr::arrange(tbl, Variable))) {
    expect_no_match(capture.output(print(cut)), "\u254c")
  }
  # Labels written anew are not another order.
  named <- tbl
  named$Variable <- sub("wt", "Weight", named$Variable)
  expect_equal(broom::tidy(named), broom::tidy(tbl))
  # Columns taken out: the typed view and the estimates are gone.
  cut <- tbl[, 1:3]
  readers$glance <- broom::glance
  for (fun in setdiff(names(readers), c("as_structured", "inline"))) {
    expect_error(
      readers[[fun]](cut),
      paste0("`", fun, "()` needs the whole regression table"),
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  expect_error(as_structured(cut), "no structured view attached")
})
