# table_regression_outcomes() on a named list of fitted models: each row
# is the exposure row of the table_regression() of its model.

.of_data <- function() {
  set.seed(20261210)
  n <- 300L
  d <- data.frame(
    trt = factor(
      sample(c("Placebo", "Drug"), n, TRUE),
      levels = c("Placebo", "Drug")
    ),
    arm3 = factor(sample(c("A", "B", "C"), n, TRUE)),
    age = round(stats::rnorm(n, 50, 10)),
    site = factor(sample(letters[1:8], n, TRUE)),
    sex = factor(sample(c("F", "M"), n, TRUE)),
    w = stats::runif(n, 0.5, 2)
  )
  d$sbp <- 130 - 4 * (d$trt == "Drug") + 0.3 * d$age + stats::rnorm(n, 0, 10)
  d$death <- stats::rbinom(n, 1, stats::plogis(-1 + 0.4 * (d$trt == "Drug")))
  d$time <- stats::rexp(n, 0.1)
  d$event <- stats::rbinom(n, 1, 0.8)
  d$sbp[1:15] <- NA
  d
}

# The exposure rows of the table_regression() of one model.
.of_rows <- function(m, expo, exponentiate = FALSE) {
  td <- broom::tidy(table_regression(
    m,
    show_columns = c("b", "ci", "p"),
    exponentiate = exponentiate
  ))
  td[td$term %in% expo & !is.na(td$estimate), , drop = FALSE]
}


# ---- 1. The numbers, model by model ---------------------------------------

test_that("each row is the exposure row of its model's table_regression()", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .of_data()
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    Event = survival::coxph(survival::Surv(time, event) ~ trt + age, d),
    SBP = stats::lm(sbp ~ trt + age, d)
  )
  tbl <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    exponentiate = TRUE
  )
  td <- broom::tidy(tbl)
  expect_identical(td$outcome, c("Death", "Event", "SBP"))
  expect_identical(td$term, rep("trtDrug", 3L))
  expect_identical(td$exponentiated, c(TRUE, TRUE, FALSE))
  for (k in seq_along(m)) {
    or <- .of_rows(m[[k]], "trtDrug", exponentiate = k < 3L)
    expect_equal(nrow(or), 1L)
    expect_equal(td$estimate[k], or$estimate, tolerance = 1e-10)
    expect_equal(td$conf.low[k], or$conf.low, tolerance = 1e-10)
    expect_equal(td$conf.high[k], or$conf.high, tolerance = 1e-10)
  }
  raw <- vapply(m, function(f) .of_rows(f, "trtDrug")$p.value, numeric(1))
  expect_equal(
    td$p.value,
    unname(stats::p.adjust(raw, "holm")),
    tolerance = 1e-10
  )
  gl <- broom::glance(tbl)
  expect_identical(gl$outcome, names(m))
  expect_identical(gl$nobs, c(300L, 300L, 285L))
})

test_that("the models the function fits and the same models fitted by hand agree", {
  skip_on_cran()
  d <- spicy::sochealth
  a <- table_regression_outcomes(
    d,
    outcomes = c(wellbeing_score, bmi, smoking),
    exposure = age,
    covariates = sex,
    family = list(smoking = stats::binomial()),
    exponentiate = TRUE
  )
  b <- table_regression_outcomes(
    outcomes = list(
      wellbeing_score = stats::lm(wellbeing_score ~ age + sex, d),
      bmi = stats::lm(bmi ~ age + sex, d),
      smoking = stats::glm(smoking ~ age + sex, stats::binomial(), d)
    ),
    exposure = age,
    exponentiate = TRUE
  )
  expect_equal(
    as.data.frame(broom::tidy(a)),
    as.data.frame(broom::tidy(b))
  )
  expect_equal(
    as.data.frame(broom::glance(a)),
    as.data.frame(broom::glance(b))
  )
  # The body and the note are the same, but for the sentence of the N:
  # models fitted by hand need not be fitted on the same data.
  pa <- capture.output(print(a))
  pb <- capture.output(print(b))
  expect_identical(pa[seq_len(8L)], pb[seq_len(8L)])
  expect_identical(
    sub(
      "Each model is fit on its own complete cases;",
      "",
      attr(a, "note", exact = TRUE),
      fixed = TRUE
    ),
    sub(
      "Each model is fit on its own sample;",
      "",
      attr(b, "note", exact = TRUE),
      fixed = TRUE
    )
  )
})


# ---- 2. Mixed classes and data --------------------------------------------

test_that("mixed scales head the column Estimate and name each measure", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .of_data()
  tbl <- table_regression_outcomes(
    outcomes = list(
      Death = stats::glm(death ~ trt + age, binomial, d),
      Event = survival::coxph(survival::Surv(time, event) ~ trt + age, d),
      SBP = stats::lm(sbp ~ trt + age, d)
    ),
    exposure = trt,
    exponentiate = TRUE
  )
  expect_snapshot(print(tbl))
})

test_that("mixed, survey and Firth models give their exposure rows", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("survey")
  skip_if_not_installed("logistf")
  d <- .of_data()
  mm <- suppressMessages(lme4::lmer(sbp ~ arm3 + age + (1 | site), d))
  des <- survey::svydesign(ids = ~site, weights = ~w, data = d)
  sv <- survey::svyglm(
    death ~ arm3 + age,
    des,
    family = stats::quasibinomial()
  )
  lf <- logistf::logistf(death ~ arm3 + age, data = d)
  m <- list(SBP = mm, Death = sv, Firth = lf)
  tbl <- suppressMessages(table_regression_outcomes(
    outcomes = m,
    exposure = arm3,
    exponentiate = TRUE,
    p_adjust = "none"
  ))
  td <- broom::tidy(tbl)
  td <- td[!is.na(td$estimate), ]
  expect_gt(nrow(td), 0L)
  for (k in seq_along(m)) {
    or <- suppressWarnings(suppressMessages(
      .of_rows(m[[k]], c("arm3B", "arm3C"), k > 1L)
    ))
    got <- td[td$outcome == names(m)[k], ]
    expect_equal(nrow(got), 2L)
    expect_equal(got$estimate, or$estimate, tolerance = 1e-8)
    expect_equal(got$p.value, or$p.value, tolerance = 1e-8)
  }
  note <- attr(tbl, "note", exact = TRUE)
  expect_match(note, "linear mixed-effects regression", fixed = TRUE)
  expect_match(note, "Death: design: cluster (site)", fixed = TRUE)
  # No random-effect row: the table holds the exposure rows only.
  expect_false(any(td$term == "site"))
})

test_that("models on subsets give their own n and the note its range", {
  skip_on_cran()
  d <- .of_data()
  tbl <- table_regression_outcomes(
    outcomes = list(
      "SBP, women" = stats::lm(sbp ~ age + trt, d, subset = sex == "F"),
      "SBP, men" = stats::lm(sbp ~ age + trt, d, subset = sex == "M")
    ),
    exposure = age
  )
  gl <- broom::glance(tbl)
  expect_identical(
    gl$nobs,
    c(
      sum(d$sex == "F" & !is.na(d$sbp)),
      sum(d$sex == "M" & !is.na(d$sbp))
    )
  )
  expect_match(
    attr(tbl, "note", exact = TRUE),
    "Each model is fit on its own sample; n varies by outcome",
    fixed = TRUE
  )
})

test_that("the note says what each model is adjusted for, and its weights", {
  skip_on_cran()
  d <- .of_data()
  tbl <- table_regression_outcomes(
    outcomes = list(
      SBP = stats::lm(sbp ~ trt + age, d, weights = w),
      Adj = stats::lm(sbp ~ trt + age + sex, d),
      Crude = stats::lm(sbp ~ trt, d)
    ),
    exposure = trt
  )
  note <- attr(tbl, "note", exact = TRUE)
  expect_match(note, "SBP: adjusted for age.", fixed = TRUE)
  expect_match(note, "Adj: adjusted for age and sex.", fixed = TRUE)
  expect_match(note, "Crude: unadjusted.", fixed = TRUE)
  expect_match(note, "SBP: weights: w.", fixed = TRUE)
})

test_that("labels = TRUE reads the labels of each model's data", {
  skip_on_cran()
  d <- .of_data()
  attr(d$age, "label") <- "Age (years)"
  attr(d$trt, "label") <- "Treatment"
  fit <- function(y) {
    stats::lm(stats::reformulate(c("trt", "age"), response = y), d)
  }
  fits <- lapply(c(SBP = "sbp", Death = "death"), fit)
  tbl <- table_regression_outcomes(
    outcomes = fits,
    exposure = "trt",
    labels = TRUE
  )
  expect_match(attr(tbl, "title", exact = TRUE), "on Treatment", fixed = TRUE)
  expect_match(
    attr(tbl, "note", exact = TRUE),
    "Adjusted for Age (years).",
    fixed = TRUE
  )
})

test_that("a non-syntactic exposure works from a tibble", {
  skip_on_cran()
  skip_if_not_installed("tibble")
  d <- tibble::as_tibble(.of_data())
  names(d)[names(d) == "trt"] <- "study arm"
  tbl <- table_regression_outcomes(
    outcomes = list(
      "Systolic BP" = stats::lm(sbp ~ `study arm` + age, d),
      "Death (any)" = stats::glm(death ~ `study arm` + age, binomial, d)
    ),
    exposure = `study arm`
  )
  td <- broom::tidy(tbl)
  expect_identical(
    td$outcome[!is.na(td$estimate)],
    c("Systolic BP", "Death (any)")
  )
})

test_that("the table of fitted models is translated", {
  skip_on_cran()
  d <- .of_data()
  withr::local_options(spicy.language = "fr")
  tbl <- table_regression_outcomes(
    outcomes = list(
      Deces = stats::glm(death ~ trt + age, binomial, d),
      Pression = stats::lm(sbp ~ trt, d)
    ),
    exposure = trt,
    exponentiate = TRUE
  )
  expect_snapshot(print(tbl))
})


test_that("a measure shown in a block label is defined as its model's table defines it", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .of_data()
  d$visits <- stats::rpois(nrow(d), 2)
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    Event = survival::coxph(survival::Surv(time, event) ~ trt + age, d),
    Visits = stats::glm(visits ~ trt + age, poisson, d)
  )
  # APA defines HR and IRR, and leaves OR, a standard abbreviation, as
  # table_regression() does for each of these models.
  note <- attr(
    table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      exponentiate = TRUE
    ),
    "note",
    exact = TRUE
  )
  expect_match(note, nb("HR = hazard ratio"), fixed = TRUE)
  expect_match(note, nb("IRR = incidence rate ratio"), fixed = TRUE)
  expect_no_match(note, "odds ratio", fixed = TRUE)
  expect_no_match(
    attr(table_regression(m$Death, exponentiate = TRUE), "note", exact = TRUE),
    "odds ratio",
    fixed = TRUE
  )
  # JAMA defines the three.
  note <- paste(
    attr(
      table_regression_outcomes(
        outcomes = m,
        exposure = trt,
        exponentiate = TRUE,
        style = "jama"
      ),
      "note",
      exact = TRUE
    ),
    collapse = "\n"
  )
  expect_match(
    note,
    "Abbreviations: HR, hazard ratio; IRR, incidence rate ratio; OR, odds ratio.",
    fixed = TRUE
  )
})

test_that("exponentiate takes one value per outcome, by position or by name", {
  skip_on_cran()
  d <- .of_data()
  d$visits <- stats::rpois(nrow(d), 2)
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    Visits = stats::glm(visits ~ trt + age, poisson, d)
  )
  named <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    exponentiate = c(Visits = FALSE, Death = TRUE)
  )
  td <- broom::tidy(named)
  expect_identical(td$outcome, c("Death", "Visits"))
  expect_identical(td$exponentiated, c(TRUE, FALSE))
  expect_equal(
    td$estimate[1L],
    .of_rows(m$Death, "trtDrug", exponentiate = TRUE)$estimate,
    tolerance = 1e-10
  )
  expect_equal(
    td$estimate[2L],
    .of_rows(m$Visits, "trtDrug")$estimate,
    tolerance = 1e-10
  )
  by_position <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    exponentiate = c(TRUE, FALSE)
  )
  expect_equal(broom::tidy(by_position), td)
  expect_error(
    table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      exponentiate = c(Death = TRUE, Other = FALSE)
    ),
    "Not a model, or given twice: \"Other\"",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      exponentiate = c(TRUE, FALSE, TRUE)
    ),
    "one TRUE or FALSE per model (2 values)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # The outcomes the function fits take it the same way.
  fitted_here <- table_regression_outcomes(
    d,
    outcomes = c(death, visits),
    exposure = trt,
    covariates = age,
    family = list(death = stats::binomial(), visits = stats::poisson()),
    exponentiate = c(visits = FALSE, death = TRUE)
  )
  expect_identical(broom::tidy(fitted_here)$exponentiated, c(TRUE, FALSE))
  expect_equal(
    broom::tidy(fitted_here)$estimate,
    td$estimate,
    tolerance = 1e-10
  )
})

test_that("the arguments of table_regression() for one table go through", {
  skip_on_cran()
  d <- .of_data()
  d$visits <- stats::rpois(nrow(d), 2)
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    Visits = stats::glm(visits ~ trt + age, poisson, d),
    SBP = stats::lm(sbp ~ trt + age, d)
  )
  # A renamed header: the measures of the block labels stay defined.
  tbl <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    exponentiate = TRUE,
    column_labels = c(b = "Effect")
  )
  out <- capture.output(print(tbl))
  expect_true(any(grepl("Effect", out, fixed = TRUE)))
  expect_true(any(grepl("Visits (IRR):", out, fixed = TRUE)))
  expect_match(
    attr(tbl, "note", exact = TRUE),
    nb("IRR = incidence rate ratio"),
    fixed = TRUE
  )
  # The raw p-value beside the adjusted one.
  tbl <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    show_columns = c("n", "b", "ci", "p", "p_adj")
  )
  td <- broom::tidy(tbl)
  expect_equal(nrow(td), 3L)
  expect_equal(
    td$p.value,
    stats::p.adjust(td$p_unadjusted, "holm"),
    tolerance = 1e-12
  )
  # The rows of the table are its outcomes.
  for (arg in list(
    list(order = "trt"),
    list(fit_stats_layout = "note"),
    list(add_rows = data.frame(x = "a", y = 1))
  )) {
    expect_error(
      do.call(
        table_regression_outcomes,
        c(list(outcomes = m, exposure = "trt"), arg)
      ),
      "table_regression_outcomes()",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
})

test_that("a table of fitted models stacks with table_stack()", {
  skip_on_cran()
  d <- .of_data()
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    SBP = stats::lm(sbp ~ trt + age, d)
  )
  fitted <- table_regression_outcomes(
    outcomes = m,
    exposure = trt,
    exponentiate = TRUE
  )
  fitted_here <- table_regression_outcomes(
    d,
    outcomes = c(sbp, death),
    exposure = trt,
    covariates = age,
    family = list(death = stats::binomial()),
    exponentiate = TRUE
  )
  out <- capture.output(print(table_stack(fitted, fitted_here)))
  expect_true(any(grepl("Panel 2:", out, fixed = TRUE)))
  expect_true(any(grepl("Death (OR):", out, fixed = TRUE)))
  expect_true(any(grepl("death (OR):", out, fixed = TRUE)))
  expect_identical(sum(grepl("^ +Drug ", out)), 4L)
})

test_that("ci_layout = \"joined\" joins the interval in both forms", {
  skip_on_cran()
  d <- .of_data()
  m <- list(
    Death = stats::glm(death ~ trt + age, binomial, d),
    SBP = stats::lm(sbp ~ trt + age, d)
  )
  one <- table_regression(m$Death, ci_layout = "joined", output = "data.frame")
  ref <- one[["95% CI"]][one$level %in% "Drug"]
  expect_length(ref, 1L)
  tables <- list(
    table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      ci_layout = "joined",
      output = "data.frame"
    ),
    table_regression_outcomes(
      d,
      outcomes = c(death, sbp),
      exposure = trt,
      covariates = age,
      family = list(death = stats::binomial()),
      ci_layout = "joined",
      output = "data.frame"
    )
  )
  for (x in tables) {
    expect_true("95% CI" %in% names(x))
    expect_false(any(c("95% CI LL", "95% CI UL") %in% names(x)))
    rows <- x[x$level %in% "Drug", ]
    expect_identical(nrow(rows), 2L)
    expect_identical(rows[["95% CI"]][1L], ref)
  }
})

# ---- 3. Refusals -----------------------------------------------------------

test_that("the list of models is checked", {
  skip_on_cran()
  d <- .of_data()
  m1 <- stats::glm(death ~ trt + age, binomial, d)
  m2 <- stats::lm(sbp ~ trt + age, d)
  expect_error(
    table_regression_outcomes(outcomes = list(m1, m2), exposure = trt),
    "must be named",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = list(a = m1, a = m2), exposure = trt),
    "must be named, once",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = list(a = m1, b = 3), exposure = trt),
    "`b` is a `numeric`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = list(a = m1), exposure = trt),
    "use `table_regression()`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = m1, b = Surv(time, event)),
      exposure = trt
    ),
    "mixes fitted models and `Surv()`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(list(a = m1, b = m2), exposure = trt),
    "goes to `outcomes`, not to `data`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(exposure = trt),
    "`data` is required",
    class = "spicy_invalid_input"
  )
})

test_that("the arguments a model carries are refused beside it", {
  skip_on_cran()
  d <- .of_data()
  m <- list(
    a = stats::glm(death ~ trt + age, binomial, d),
    b = stats::lm(sbp ~ trt + age, d)
  )
  typed <- list(
    list(data = d),
    list(covariates = quote(age)),
    list(method = "glm"),
    list(family = stats::binomial()),
    list(weights = quote(w)),
    list(complete_cases = TRUE)
  )
  for (arg in typed) {
    expect_error(
      do.call(
        table_regression_outcomes,
        c(list(outcomes = m, exposure = "trt"), arg)
      ),
      sprintf("`%s` does not go with a list of fitted models", names(arg)),
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    table_regression_outcomes(outcomes = m, exposure = trt, show_re = TRUE),
    "`show_re = TRUE` is not available",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = m, exposure = trt, cluster = d$site),
    "must name a column of each model's data",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = m, exposure = c("a", "b")),
    "must name one term",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(outcomes = m, exposure = a),
    "also the exposure",
    class = "spicy_invalid_input"
  )
})

test_that("an exposure absent, transformed or in an interaction names its model", {
  skip_on_cran()
  d <- .of_data()
  ml <- stats::lm(sbp ~ trt + age, d)
  expect_error(
    table_regression_outcomes(outcomes = list(a = ml, b = ml), exposure = sex),
    "`sex` is not a term of the model for `a`",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = ml, b = stats::lm(sbp ~ trt * age, d)),
      exposure = trt
    ),
    "in an interaction in the model for `b` (`trt:age`)",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = stats::lm(sbp ~ log(age) + trt, d), b = ml),
      exposure = age
    ),
    "enters the model for `a` as `log(age)`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = stats::lm(sbp ~ age + I(age^2) + trt, d), b = ml),
      exposure = age
    ),
    "as `I(age^2)`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("an exposure coded differently across the models is refused", {
  skip_on_cran()
  d <- .of_data()
  d2 <- d
  d2$trt <- stats::relevel(d2$trt, "Drug")
  d3 <- d
  d3$trt <- as.numeric(d3$trt == "Drug")
  ml <- stats::lm(sbp ~ trt + age, d)
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = ml, b = stats::lm(sbp ~ trt + age, d2)),
      exposure = trt
    ),
    "same coefficients in every model",
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = ml, b = stats::lm(sbp ~ trt + age, d3)),
      exposure = trt
    ),
    "same coefficients in every model",
    class = "spicy_invalid_input"
  )
})

test_that("a model with one exposure row per outcome level is refused", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- .of_data()
  mn <- nnet::multinom(arm3 ~ trt, d, trace = FALSE)
  expect_error(
    table_regression_outcomes(
      outcomes = list(Arm = mn, SBP = stats::lm(sbp ~ trt, d)),
      exposure = trt
    ),
    "one row per level of its outcome",
    class = "spicy_unsupported"
  )
})

test_that("Bayesian and frequentist models are not mixed", {
  skip_on_cran()
  d <- .of_data()
  fake <- structure(list(), class = c("stanreg", "glm", "lm"))
  expect_error(
    .outcomes_refuse_mixed_bayes(list(a = fake, b = stats::lm(sbp ~ trt, d))),
    "mixes Bayesian and frequentist",
    class = "spicy_invalid_input"
  )
})

test_that("a variance one model of the list refuses names the models", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .of_data()
  mm <- suppressMessages(lme4::lmer(sbp ~ trt + age + (1 | site), d))
  expect_error(
    suppressMessages(table_regression_outcomes(
      outcomes = list(a = mm, b = stats::lm(sbp ~ trt + age, d)),
      exposure = trt,
      vcov = "HC3"
    )),
    "`vcov = \"HC3\"` is not available for the model of `a` (`lmerMod`).",
    fixed = TRUE,
    class = "spicy_unsupported_vcov"
  )
})


# ---- 4. Every class of the registry ---------------------------------------

# Each class fixture twice in the list, under two names, the exposure its
# first main-effect term: the row of each outcome is the exposure row of
# the fixture's own table_regression(), cell by cell, or the table is
# refused by a classed error. Never a base error.
for (id in names(.CLASS_FIXTURES)) {
  local({
    fx_id <- id
    test_that(sprintf("a list of fitted models takes the %s fixture", fx_id), {
      skip_on_cran()
      fit <- .class_fixture(fx_id)
      labs <- .outcomes_fit_term_labels(fit)
      ex <- labs[!grepl("[:(]", labs)][1L]
      if (is.null(labs) || is.na(ex)) {
        ex <- "x"
      }
      out <- tryCatch(
        suppressWarnings(suppressMessages(table_regression_outcomes(
          outcomes = list(first = fit, second = fit),
          exposure = !!ex,
          p_adjust = "none"
        ))),
        error = function(e) e
      )
      if (inherits(out, "error")) {
        expect_s3_class(out, "spicy_error")
        return(invisible())
      }
      td <- broom::tidy(out)
      td <- td[
        td$outcome == "first" & td$estimate_type == "B" & !is.na(td$estimate),
      ]
      expect_gt(nrow(td), 0L)
      ref <- broom::tidy(suppressWarnings(suppressMessages(
        table_regression(fit, show_columns = c("b", "ci", "p"))
      )))
      ref <- ref[
        ref$estimate_type == "B" & ref$term %in% td$term & !is.na(ref$estimate),
      ]
      ref <- ref[match(td$term, ref$term), ]
      expect_identical(ref$term, td$term)
      for (col in c("estimate", "conf.low", "conf.high", "p.value")) {
        expect_equal(td[[col]], ref[[col]], tolerance = 1e-10)
      }
    })
  })
}

test_that("a zero-inflated model with the exposure in both parts is refused", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- .class_fixture_data()
  zi <- pscl::zeroinfl(zcnt ~ x | x, data = d)
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = zi, b = stats::glm(cnt ~ x, poisson, d)),
      exposure = x
    ),
    "in more than one component",
    class = "spicy_unsupported"
  )
})

test_that("the grouping factors of a mixed model are named in the note", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  d <- .of_data()
  tbl <- suppressMessages(table_regression_outcomes(
    outcomes = list(
      SBP = lme4::lmer(sbp ~ trt + age + (1 | site), d),
      Death = stats::glm(death ~ trt + age, binomial, d)
    ),
    exposure = trt
  ))
  expect_match(
    attr(tbl, "note", exact = TRUE),
    "SBP: random effects: site.",
    fixed = TRUE
  )
})


# ---- 5. Class-specific columns --------------------------------------------

test_that("a column only some models have leaves the others' cells empty", {
  skip_on_cran()
  skip_if_not_installed("survival")
  d <- .of_data()
  tbl <- table_regression_outcomes(
    outcomes = list(
      Death = stats::glm(death ~ trt + age, binomial, d),
      Event = survival::coxph(survival::Surv(time, event) ~ trt + age, d)
    ),
    exposure = trt,
    show_columns = c("n", "b", "ci", "p", "rmst"),
    tau = 5,
    boot_n = 20
  )
  td <- broom::tidy(tbl)
  expect_true(any(td$estimate_type == "rmst" & td$outcome == "Event"))
  expect_false(any(td$estimate_type == "rmst" & td$outcome == "Death"))
})
