skip_on_cran()

# `fit_stats_layout = "note"`: the fit statistics leave the body for one
# sentence per model at the head of the paragraph of the sample.

note_of <- function(x) gsub("\u00A0", " ", attr(x, "note"), fixed = TRUE)

m1 <- lm(mpg ~ wt + hp, data = mtcars)
m2 <- suppressWarnings(glm(am ~ wt + hp, data = mtcars, family = binomial))
m0 <- lm(mpg ~ wt, data = mtcars)

# The values of the fits, as the note prints them.
f2 <- function(x) formatC(x, format = "f", digits = 2)
f1 <- function(x) formatC(x, format = "f", digits = 1)
r2 <- function(m) f2(summary(m)$r.squared)
adj <- function(m) f2(summary(m)$adj.r.squared)

test_that("note layout: one sentence after the model type, no fit rows", {
  x <- table_regression(m1, fit_stats_layout = "note")
  expect_identical(
    note_of(x),
    paste0(
      "Note. Linear regression. N = ",
      nobs(m1),
      ", R² = ",
      r2(m1),
      ", Adj. R² = ",
      adj(m1),
      ". ",
      "Std. errors: classical (OLS). CI = confidence interval."
    )
  )
  out <- paste(capture.output(print(x)), collapse = "\n")
  expect_false(grepl("Adj. R² │", out, fixed = TRUE))
  expect_identical(attr(x, "fit_stats_layout"), "note")
  # The default keeps its rows and has no such sentence.
  d <- table_regression(m1)
  expect_false(grepl("N = 32", note_of(d), fixed = TRUE))
})

test_that("note layout: one sentence per model, labelled", {
  x <- table_regression(list(m1, m2), fit_stats_layout = "note")
  nt <- note_of(x)
  expect_match(
    nt,
    paste0(
      "Model 1: N = ",
      nobs(m1),
      ", R² = ",
      r2(m1),
      ", Adj. R² = ",
      adj(m1),
      ", AIC = ",
      f1(AIC(m1)),
      "."
    ),
    fixed = TRUE
  )
  expect_match(
    nt,
    "Model 2: N = 32, R² (Tjur) = 0.81, R² (McFadden) = 0.77, AIC = 16.1.",
    fixed = TRUE
  )
  # Named models give their names.
  y <- table_regression(list(Small = m0, Full = m1), fit_stats_layout = "note")
  expect_match(note_of(y), "Small: N = 32, R² = 0.75", fixed = TRUE)
  expect_match(note_of(y), "Full: N = 32, R² = 0.83", fixed = TRUE)
})

test_that("note layout: a decimal comma separates the items with semicolons", {
  x <- table_regression(
    list(m1, m2),
    fit_stats_layout = "note",
    decimal_mark = ","
  )
  expect_match(
    note_of(x),
    "Model 1: N = 32; R² = 0,83; Adj. R² = 0,81; AIC = 156,7.",
    fixed = TRUE
  )
  withr::local_options(spicy.language = "fr")
  y <- table_regression(m1, fit_stats_layout = "note", decimal_mark = ",")
  expect_match(
    note_of(y),
    "N = 32 ; R² = 0,83 ; R² ajusté = 0,81.",
    fixed = TRUE
  )
  # The French item and N keys fall back to the English ones, with the
  # non-breaking spaces of the i18n conventions.
  expect_match(attr(y, "note"), "N\u00A0=\u00A032", fixed = TRUE)
})

test_that("note layout: nested tests keep their df, with semicolons", {
  x <- table_regression(list(m0, m1), nested = TRUE, fit_stats_layout = "note")
  expect_match(
    note_of(x),
    paste0(
      "Model 2: N = 32; R² = ",
      r2(m1),
      "; Adj. R² = ",
      adj(m1),
      "; ",
      "ΔR² = +",
      f2(summary(m1)$r.squared - summary(m0)$r.squared),
      "; F-change = 12.38 (1, 29); p (change) = .001."
    ),
    fixed = TRUE
  )
  # One separator for the whole note: Model 1, whose items hold no
  # comma, takes the semicolons of Model 2.
  expect_match(
    note_of(x),
    paste0("Model 1: N = 32; R² = ", r2(m0), "; Adj. R² = ", adj(m0), "."),
    fixed = TRUE
  )
})

test_that("note layout: a multinomial model is one model, unnamed", {
  skip_if_not_installed("nnet")
  mn <- nnet::multinom(factor(gear) ~ wt, data = mtcars, trace = FALSE)
  nt <- note_of(table_regression(mn, fit_stats_layout = "note"))
  # nnet has no nobs() method: the count is the rows of the data.
  expect_match(nt, paste0("N = ", nrow(mtcars), ", "), fixed = TRUE)
  expect_no_match(nt, "Model 1:", fixed = TRUE)
  # Beside another model, each is named.
  nt2 <- note_of(table_regression(list(mn, m1), fit_stats_layout = "note"))
  expect_match(nt2, "Model 1: N = 32", fixed = TRUE)
  expect_match(nt2, "Model 2: N = 32", fixed = TRUE)
})

test_that("note layout: mixed models give their groups and ICC", {
  skip_if_not_installed("lme4")
  mm <- lme4::lmer(Reaction ~ Days + (1 | Subject), data = lme4::sleepstudy)
  x <- suppressMessages(table_regression(mm, fit_stats_layout = "note"))
  expect_match(
    note_of(x),
    "N = 180, Groups (Subject) = 18, ICC = 0.59,",
    fixed = TRUE
  )
})

test_that("note layout: the rich engines have no fit rows", {
  skip_if_not_installed("tinytable")
  skip_if_not_installed("flextable", "0.9.10")
  skip_if_not_installed("gt")
  tt <- table_regression(m1, fit_stats_layout = "note", output = "tinytable")
  expect_identical(nrow(tt@data), 3L)
  ft <- table_regression(m1, fit_stats_layout = "note", output = "flextable")
  expect_identical(nrow(ft$body$dataset), 3L)
  g <- table_regression(m1, fit_stats_layout = "note", output = "gt")
  expect_identical(nrow(g[["_data"]]), 3L)
})

test_that("note layout: data.frame has no fit rows, glance keeps them", {
  df <- table_regression(m1, fit_stats_layout = "note", output = "data.frame")
  expect_identical(unique(df$.row_role), "coef")
  gl <- broom::glance(table_regression(m1, fit_stats_layout = "note"))
  expect_identical(gl$nobs, 32L)
  expect_equal(gl$r.squared, summary(m1)$r.squared)
})

test_that("note layout: stacked panels, uv and table_stack name their models", {
  x <- table_regression(
    list(m1, m2),
    fit_stats_layout = "note",
    layout = "stacked"
  )
  expect_match(
    note_of(x),
    "mpg: linear regression. N = 32, R² = 0.83",
    fixed = TRUE
  )
  expect_match(
    note_of(x),
    "am: logistic regression. N = 32, R² (Tjur) = 0.81",
    fixed = TRUE
  )
  u <- table_regression_uv(mtcars, mpg, c(wt, hp), fit_stats_layout = "note")
  expect_match(note_of(u), "Multivariable: N = 32, R² = 0.83", fixed = TRUE)
  s <- table_stack(
    A = table_regression(m1, fit_stats_layout = "note"),
    B = table_regression(m2, fit_stats_layout = "note")
  )
  expect_match(
    note_of(s),
    "A: linear regression. N = 32, R² = 0.83",
    fixed = TRUE
  )
  expect_match(
    note_of(s),
    "B: logistic regression. N = 32, R² (Tjur) = 0.81",
    fixed = TRUE
  )
})

test_that("note layout: refused with fit statistics alone and in outcomes", {
  expect_error(
    table_regression(m1, show_columns = "none", fit_stats_layout = "note"),
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      mtcars,
      exposure = wt,
      outcomes = c(mpg, qsec),
      fit_stats_layout = "note"
    ),
    "not available for `table_regression_outcomes()`",
    fixed = TRUE
  )
})
