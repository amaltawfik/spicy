# Coverage tests for the "rows of the fit" helpers of the 2026-12-17 lots:
# nested_data_mismatch() and the readers it calls (R/regression_nested.R),
# the design and title of a selection fit
# (R/regression_frame_flexsurv_selection.R), the labels .nlme_get_data()
# gives back (R/regression_frame_nlme.R) and the cluster passed to
# clubSandwich (R/vcov.R). Each test goes through table_regression() with
# a real fit and checks what the table shows.

# Every warning of an expression, classes kept: a test filters the ones
# it expects and checks that none is left.
.cr_warnings <- function(expr) {
  w <- list()
  value <- withCallingHandlers(expr, warning = function(cnd) {
    w[[length(w) + 1L]] <<- cnd
    invokeRestart("muffleWarning")
  })
  list(value = value, warnings = w)
}

.cr_cell <- function(df, variable, column) {
  df[[column]][df$variable == variable]
}


# ---- nested_data_mismatch(): frames of different sizes -------------------

test_that("nested = TRUE leaves a pair on frames of different sizes empty", {
  skip_on_cran()
  skip_if_not_installed("MASS")
  # Both fits report n = 185: the first has four rows of zero weight in
  # its 189-row frame, the second dropped four other rows. Same n, other
  # data: n alone would have let the pair through.
  bw <- MASS::birthwt
  w <- rep(1, nrow(bw))
  w[1:4] <- 0
  m1 <- lm(bwt ~ age, data = bw, weights = w)
  m2 <- lm(bwt ~ age + lwt, data = bw[-(5:8), ])
  expect_equal(c(nobs(m1), nobs(m2)), c(185L, 185L))
  res <- .cr_warnings(
    table_regression(list(m1, m2), nested = TRUE, output = "data.frame")
  )
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_fallback")
  expect_match(
    conditionMessage(res$warnings[[1L]]),
    "could not compare Model 2 with Model 1.*fitted on different data: 189 rows, then 185"
  )
  # The pair has no change rows; on the same data it has them.
  expect_false(any(grepl("_change$", res$value$variable)))
  m3 <- lm(bwt ~ age + lwt, data = bw, weights = w)
  same <- table_regression(list(m1, m3), nested = TRUE, output = "data.frame")
  expect_true("r2_change" %in% same$variable)
})


# ---- nested_nlme_frame(): data changed since the fit ---------------------

test_that("two lme fits whose data changed are compared on what they kept", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  d <- as.data.frame(nlme::Orthodont)
  m1 <- nlme::lme(
    distance ~ age,
    random = ~ 1 | Subject,
    data = d,
    method = "ML",
    keep.data = FALSE
  )
  m2 <- nlme::lme(
    distance ~ age + Sex,
    random = ~ 1 | Subject,
    data = d,
    method = "ML",
    keep.data = FALSE
  )
  d$distance <- d$distance + 1
  # The data are no longer those of the fits: no frame is read, and no
  # pair is refused for want of one.
  expect_null(spicy:::nested_nlme_frame(m1))
  expect_null(spicy:::nested_data_mismatch(m1, m2))
  res <- .cr_warnings(
    table_regression(list(m1, m2), nested = TRUE, output = "data.frame")
  )
  expect_length(res$warnings, 1L)
  expect_s3_class(res$warnings[[1L]], "spicy_fallback")
  expect_match(conditionMessage(res$warnings[[1L]]), "cannot be found")
  # The change test is the one nlme computes from the fits:
  # nlme::anova.lme(m1, m2) gives L.Ratio = 8.533057, p = 0.0035.
  av <- nlme::anova.lme(m1, m2)
  expect_equal(
    .cr_cell(res$value, "lrt_change", "Model 2: B"),
    av$L.Ratio[[2L]],
    tolerance = 1e-6
  )
  expect_equal(
    .cr_cell(res$value, "p_change", "Model 2: B"),
    av$`p-value`[[2L]],
    tolerance = 1e-6
  )
})


# ---- nested_fit_response(): an S4 fit keeps no response -----------------

test_that("a gls whose data changed, then an lmer, reach the engine's refusal", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  skip_if_not_installed("lme4")
  d <- as.data.frame(nlme::Orthodont)
  g0 <- nlme::gls(distance ~ age, data = d, method = "ML")
  l1 <- lme4::lmer(distance ~ age + (1 | Subject), data = d, REML = FALSE)
  d$distance <- d$distance + 1
  # No frame for the gls, and an S4 fit has no `y` to compare: the data
  # check says nothing, and the comparison is left to anova().
  expect_null(spicy:::nested_fit_frame(g0))
  expect_null(spicy:::nested_fit_response(l1))
  expect_null(spicy:::nested_data_mismatch(g0, l1))
  expect_error(
    withCallingHandlers(
      table_regression(list(g0, l1), nested = TRUE),
      warning = function(w) {
        if (
          inherits(w, "spicy_fallback") &&
            grepl("cannot be found", conditionMessage(w))
        ) {
          invokeRestart("muffleWarning")
        }
      }
    ),
    "own `anova\\(\\)` method refused",
    class = "spicy_invalid_input"
  )
})


# ---- .nlme_get_data(): the label of a column survives the subset -------

test_that("an lme fitted with `subset` keeps the label of its outcome", {
  skip_on_cran()
  skip_if_not_installed("nlme")
  # The data are gone from where the model was fitted: only the copy the
  # lme kept (keep.data = TRUE, the default) holds the label.
  fit <- local({
    d <- as.data.frame(nlme::Orthodont)
    attr(d$distance, "label") <- "Distance (mm)"
    f <- nlme::lme(
      distance ~ age,
      random = ~ 1 | Subject,
      data = d,
      subset = Sex == "Male"
    )
    rm(d)
    f
  })
  # The rows of the kept data are indexed (64 of 108), which drops the
  # attribute of a plain column: it is given back.
  rows <- spicy:::.nlme_get_data(fit)
  expect_equal(nrow(rows), 64L)
  expect_identical(attr(rows$distance, "label"), "Distance (mm)")
  out <- capture.output(print(table_regression(fit, labels = TRUE)))
  expect_match(out[[1L]], ": Distance (mm)", fixed = TRUE)
  out <- capture.output(print(table_regression(fit, labels = FALSE)))
  expect_match(out[[1L]], ": distance$")
})


# ---- .selection_design(): no data, no terms ----------------------------

test_that("a selection fit whose data are gone reads the frames it keeps", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  dd <- Mroz87
  dd$city_f <- factor(dd$city, labels = c("rural", "city"))
  fs <- lfp ~ age + kids5 + educ
  fo <- wage ~ exper + educ + city_f
  fit <- sampleSelection::selection(fs, fo, data = dd)
  from <- 0.9 * stats::coef(fit)
  given <- sampleSelection::selection(fs, fo, data = dd, start = from)
  with_data <- table_regression(fit, output = "data.frame")
  expect_true("rural" %in% with_data$level)
  rm(dd)
  # The start in two steps holds the frames of the two equations.
  expect_equal(table_regression(fit, output = "data.frame"), with_data)
  # A fit given `start` has none, and the design of the factor cannot be
  # rebuilt: the level keeps the name of its coefficient and no reference
  # row is made.
  expect_null(spicy:::.selection_design(
    given,
    "outcome",
    c("(Intercept)", "exper", "educ", "city_fcity")
  ))
  res <- .cr_warnings(table_regression(given, output = "data.frame"))
  expect_length(res$warnings, 0L)
  expect_true("city_fcity" %in% res$value$variable)
  expect_false(any(res$value$.row_role == "reference"))
  expect_equal(
    .cr_cell(res$value, "city_fcity", "Outcome: B"),
    stats::coef(given)[["city_fcity"]]
  )
})

test_that("a selection fit without its terms is titled 'outcome'", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  data("Mroz87", package = "sampleSelection", envir = environment())
  Mroz87$city_f <- factor(Mroz87$city, labels = c("rural", "city"))
  fs <- lfp ~ age + kids5 + educ
  fo <- wage ~ exper + educ + city_f
  # Formulas passed as objects: the call holds symbols. A fit stripped of
  # the terms it keeps (termsS, termsO) has no terms anywhere.
  fit <- sampleSelection::selection(fs, fo, data = Mroz87)
  fit$termsS <- NULL
  fit$termsO <- NULL
  expect_null(spicy:::.selection_equation_terms(fit, "outcome"))
  expect_null(spicy:::.selection_design(fit, "outcome", "x"))
  out <- capture.output(print(table_regression(fit)))
  expect_match(out[[1L]], "selection model: outcome$")
  df <- table_regression(fit, output = "data.frame")
  expect_true(all(c("city_fcity", "kids5") %in% df$variable))
  expect_false(any(df$.row_role == "reference"))
})


# ---- resolve_cluster(): a cluster that is not a vector -------------------

test_that("a data frame as cluster is refused before any engine reads it", {
  skip_on_cran()
  skip_if_not_installed("clubSandwich")
  skip_if_not_installed("sandwich")
  skip_if_not_installed("MASS")
  refusal <- paste0(
    "`cluster` must be a formula, a column name or a vector.*",
    "data frame with 1 column.*cluster = ~region"
  )
  fit <- lm(mpg ~ wt, data = mtcars)
  # The column and the formula give the standard errors clubSandwich
  # computes on that column; the data frame that holds it is refused, and
  # no classical variance is put in its place.
  se <- function(cluster) {
    out <- table_regression(
      fit,
      vcov = "CR2",
      cluster = cluster,
      output = "long"
    )
    out[["std.error"]]
  }
  cr2 <- sqrt(diag(
    clubSandwich::vcovCR(fit, cluster = mtcars$cyl, type = "CR2")
  ))
  expect_equal(se(mtcars$cyl), unname(cr2), tolerance = 1e-10)
  expect_equal(se(~cyl), unname(cr2), tolerance = 1e-10)
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = mtcars["cyl"]),
    refusal,
    class = "spicy_invalid_input"
  )
  # The same words where sandwich computes the variance, where the data
  # frame gave another refusal.
  po <- MASS::polr(
    Sat ~ Infl + Type,
    weights = Freq,
    data = MASS::housing,
    Hess = TRUE
  )
  expect_no_error(
    table_regression(po, vcov = "CR1", cluster = MASS::housing$Cont)
  )
  expect_error(
    table_regression(po, vcov = "CR1", cluster = MASS::housing["Cont"]),
    refusal,
    class = "spicy_invalid_input"
  )
  # Two columns are not read as two-way clustering nor as a crossing.
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = mtcars[c("cyl", "gear")]),
    "data frame with 2 columns",
    class = "spicy_invalid_input"
  )
  # In a list of one cluster per model, and for any object that is not a
  # vector.
  expect_error(
    table_regression(
      list(fit, fit),
      vcov = "CR2",
      cluster = list(mtcars$cyl, mtcars["cyl"])
    ),
    refusal,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression(fit, vcov = "CR2", cluster = list(list(1, 2))),
    "an object of class \"list\"",
    class = "spicy_invalid_input"
  )
})
