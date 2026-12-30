# ---------------------------------------------------------------------------
# Mixed models whose random part has another covariance structure than
# `(x | g)`: the rows of the table, the degrees of freedom of the LR test
# of the random part, the tests of each term.
# ---------------------------------------------------------------------------

.res_data <- function() {
  s <- lme4::sleepstudy
  s$day <- factor(s$Days)
  s
}

.res_tmb <- function(rhs, d = .res_data()) {
  f <- stats::as.formula(paste("Reaction ~ Days +", rhs))
  suppressWarnings(glmmTMB::glmmTMB(f, data = d))
}

.res_rows <- function(x) {
  out <- utils::capture.output(print(x))
  grep("[\u03c3\u03c1] ", out, value = TRUE)
}

test_that("the LR test of the random part counts the parameters of the structure", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # The parameters the random part adds to the likelihood of the linear
  # model.
  linear <- attr(
    stats::logLik(stats::lm(Reaction ~ Days, lme4::sleepstudy)),
    "df"
  )
  for (rhs in c(
    "(1 | Subject)",
    "(Days | Subject)",
    "(Days || Subject)",
    "diag(Days | Subject)",
    "ar1(0 + day | Subject)",
    "(1 | Subject) + (0 + Days | Subject)"
  )) {
    fit <- .res_tmb(rhs)
    expect_equal(
      .compute_null_model_lrt(fit)$df,
      attr(stats::logLik(fit), "df") - linear,
      info = rhs
    )
  }
  # 0.14.1 counted a covariance of 0, and the 55 of an unstructured
  # matrix for ar1().
  expect_equal(.compute_null_model_lrt(.res_tmb("(Days || Subject)"))$df, 2)
  expect_equal(
    .compute_null_model_lrt(.res_tmb("ar1(0 + day | Subject)"))$df,
    2
  )
  fit <- lme4::lmer(
    Reaction ~ Days + (Days || Subject),
    lme4::sleepstudy,
    REML = FALSE
  )
  expect_equal(.merMod_n_re_params(fit), 2)
  expect_equal(.compute_null_model_lrt(fit)$df, 2)
})

test_that("the LR test of an lme fit counts the parameters of its pdMat", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  df_of <- function(random) {
    fit <- nlme::lme(Reaction ~ Days, data = s, random = random)
    .compute_null_model_lrt(fit)$df
  }
  expect_equal(df_of(~ Days | Subject), 3)
  expect_equal(df_of(list(Subject = nlme::pdDiag(~Days))), 2)
  expect_equal(df_of(~ 1 | Subject), 1)
})

test_that("the two bars of `(x || g)` have one group name", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  # Both engines name the second bar "Subject.1"; 0.14.1 showed it, took
  # it for a second grouping factor and lost its test.
  s <- lme4::sleepstudy
  s$half <- factor(rep(1:6, 30))
  fits <- list(
    lmer = lme4::lmer(Reaction ~ Days + (Days || Subject), s),
    glmmTMB = .res_tmb("(1 | Subject) + (0 + Days | Subject)", s)
  )
  for (nm in names(fits)) {
    tab <- table_regression(fits[[nm]], re_test = "lrt")
    rows <- .res_rows(tab)
    expect_length(rows, 3L)
    expect_match(rows[1L], "\u03c3 Subject (Intercept)", fixed = TRUE)
    expect_match(rows[2L], "\u03c3 Subject Days", fixed = TRUE)
    # The p-value of each term.
    expect_match(rows[1L], "<\\.001 *$", info = nm)
    expect_match(rows[2L], "<\\.001 *$", info = nm)
    text <- paste(utils::capture.output(print(tab)), collapse = " ")
    expect_no_match(text, "Subject.1", fixed = TRUE)
    expect_no_match(text, "several grouping factors", fixed = TRUE)
  }
  # A second factor comes after the two rows of the first.
  crossed <- suppressMessages(suppressWarnings(
    lme4::lmer(Reaction ~ Days + (Days || Subject) + (1 | half), s)
  ))
  rows <- .res_rows(suppressWarnings(table_regression(crossed)))
  expect_match(rows[1L], "Subject (Intercept)", fixed = TRUE)
  expect_match(rows[2L], "Subject Days", fixed = TRUE)
  expect_match(rows[3L], "half (Intercept)", fixed = TRUE)
})

test_that("a group whose own name ends in .1 keeps it", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  s <- lme4::sleepstudy
  s$Subject.1 <- s$Subject
  fit <- lme4::lmer(Reaction ~ Days + (1 | Subject.1), s)
  expect_match(
    .res_rows(table_regression(fit))[1L],
    "Subject.1 (Intercept)",
    fixed = TRUE
  )
})

test_that("a diagonal structure has no correlation row", {
  skip_on_cran()
  skip_if_not_installed("lme4", "2.0-0")
  skip_if_not_installed("glmmTMB")
  f <- Reaction ~ Days + diag(Days | Subject)
  for (fit in list(
    lme4::lmer(f, lme4::sleepstudy),
    .res_tmb("diag(Days | Subject)")
  )) {
    rows <- .res_rows(suppressWarnings(table_regression(fit)))
    expect_length(rows, 3L)
    expect_false(any(grepl("\u03c1", rows)))
  }
})

test_that("the tests of each term are left out for another structure, with a warning", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  fit <- .res_tmb("diag(Days | Subject)")
  expect_warning(
    tab <- table_regression(fit, re_test = "lrt"),
    "covariance structure `diag(Days | Subject)`",
    fixed = TRUE,
    class = "spicy_fallback"
  )
  expect_true(all(grepl("\u2013 *$", .res_rows(tab))))
  # No row has a p-value, and the note describes none.
  expect_no_match(attr(tab, "note"), "Random-effect p-values", fixed = TRUE)
  # `us()` is the structure of `(Days | Subject)`.
  us <- .res_tmb("us(Days | Subject)")
  expect_no_warning(tab <- table_regression(us, re_test = "lrt"))
  expect_equal(
    .res_rows(tab),
    .res_rows(table_regression(.res_tmb("(Days | Subject)"), re_test = "lrt"))
  )
})

test_that("the R2 of an lme fit is the same under na.exclude and na.omit", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- as.data.frame(nlme::Orthodont)
  d$w <- rep(c(1, 2, 3, 4), length.out = nrow(d))
  d$age[c(3, 50)] <- NA
  d$distance[9] <- NA
  for (var_fun in list(NULL, nlme::varFixed(~w))) {
    f <- function(na_fun) {
      m <- nlme::lme(
        distance ~ age,
        random = ~ 1 | Subject,
        data = d,
        weights = var_fun,
        na.action = na_fun
      )
      unlist(.nakagawa_r2(m))
    }
    omit <- f(na.omit)
    expect_false(anyNA(omit))
    # The same fit twice, no refit of another model.
    expect_equal(f(na.exclude), omit, tolerance = 1e-8)
  }
})
