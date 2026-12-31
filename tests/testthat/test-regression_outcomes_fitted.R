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
  # The raw p of each model's own table, adjusted by p.adjust().
  raw <- vapply(m, function(f) .of_rows(f, "trtDrug")$p.value, numeric(1))
  expect_equal(td$p_unadjusted, unname(raw), tolerance = 1e-12)
  expect_equal(
    td$p.value,
    unname(stats::p.adjust(raw, "holm")),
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
  # An object of the class alone: the refusal reads the class. The table
  # of Bayesian models (no p column by default) has no test here: the
  # Stan toolchain of the test machine does not fit models.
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
# the fixture's own table_regression(), cell by cell. The fixtures a table
# of outcomes refuses are listed with the class of their refusal: one row
# per outcome level (multinom, mblogit), alternatives (mlogit), terms that cannot
# be read (selection), parameters (nls), an exposure that is not a
# term of the second stage (feols_iv, whose first term is instrumented),
# one row per linear predictor (vglm) and one per category
# (vglm_multinomial).
.of_refused <- c(
  multinom = "spicy_unsupported",
  mblogit = "spicy_unsupported",
  mlogit = "spicy_unsupported",
  selection = "spicy_unsupported",
  nls = "spicy_unsupported",
  feols_iv = "spicy_invalid_input",
  vglm = "spicy_unsupported",
  vglm_multinomial = "spicy_unsupported"
)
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
      if (fx_id %in% names(.of_refused)) {
        expect_s3_class(out, .of_refused[[fx_id]])
        return(invisible())
      }
      expect_s3_class(out, "spicy_regression_table")
      td <- broom::tidy(out)
      td <- td[
        td$outcome == "first" & td$estimate_type == "B" & !is.na(td$estimate),
      ]
      expect_gt(nrow(td), 0L)
      # A Bayesian fit has no p-value: its own table refuses the token,
      # and the rows of the outcomes carry none.
      bayes <- inherits(fit, c("stanreg", "brmsfit"))
      ref <- broom::tidy(suppressWarnings(suppressMessages(
        table_regression(
          fit,
          show_columns = if (bayes) c("b", "ci") else c("b", "ci", "p")
        )
      )))
      ref <- ref[
        ref$estimate_type == "B" & ref$term %in% td$term & !is.na(ref$estimate),
      ]
      ref <- ref[match(td$term, ref$term), ]
      expect_identical(ref$term, td$term)
      for (col in c("estimate", "conf.low", "conf.high")) {
        expect_equal(td[[col]], ref[[col]], tolerance = 1e-10)
      }
      if (bayes) {
        expect_true(all(is.na(td$p.value)))
      } else {
        expect_equal(td$p.value, ref$p.value, tolerance = 1e-10)
      }
    })
  })
}

test_that("a vglm model of several linear predictors says why it is refused", {
  skip_on_cran()
  fit <- .class_fixture("vglm")
  expect_error(
    table_regression_outcomes(outcomes = list(a = fit, b = fit), exposure = x),
    "The `vglm` model for `a` has one set of coefficients per linear predictor.",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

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


# ---- 6. After the audit ----------------------------------------------------

test_that("cluster is read in the data of each model", {
  skip_on_cran()
  skip_if_not_installed("sandwich")
  d <- .of_data()
  # Two models fitted on different data, `site` a term of the first only.
  m <- list(
    A = stats::lm(sbp ~ trt + age + site, d),
    B = stats::glm(death ~ trt + age, binomial, d[d$sex == "F", ])
  )
  for (cl in list(~site, "site")) {
    tbl <- table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      vcov = "CR1",
      cluster = cl,
      p_adjust = "none"
    )
    td <- broom::tidy(tbl)
    expect_equal(nrow(td), 2L)
    for (k in seq_along(m)) {
      one <- broom::tidy(table_regression(
        m[[k]],
        vcov = "CR1",
        cluster = ~site
      ))
      one <- one[one$term == "trtDrug", ]
      expect_equal(nrow(one), 1L)
      expect_equal(td$estimate[k], one$estimate, tolerance = 1e-10)
      expect_equal(td$std.error[k], one$std.error, tolerance = 1e-10)
      expect_equal(td$p.value[k], one$p.value, tolerance = 1e-10)
    }
  }
  expect_match(
    attr(tbl, "note", exact = TRUE),
    "clusters by site",
    fixed = TRUE
  )
  d3 <- d
  d3$site <- NULL
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = m$A, B = stats::lm(sbp ~ trt + age, d3)),
      exposure = trt,
      vcov = "CR1",
      cluster = ~site
    ),
    "`cluster` cannot be read in the data of the model for `B`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("an element that cannot be evaluated is named with its error", {
  skip_on_cran()
  d <- .of_data()
  m1 <- stats::lm(sbp ~ trt + age, d)
  err <- tryCatch(
    table_regression_outcomes(
      outcomes = list(A = m1, B = spicy_no_such_object_xyz),
      exposure = trt
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err),
    "The element `B` of `outcomes` cannot be evaluated.",
    fixed = TRUE
  )
  expect_match(
    conditionMessage(err$parent),
    "spicy_no_such_object_xyz",
    fixed = TRUE
  )
  # A fit that fails, every element failing: the first is named.
  err <- tryCatch(
    table_regression_outcomes(
      outcomes = list(
        A = stats::lm(sbp ~ spicy_no_such_var_xyz, d),
        B = spicy_no_such_object_xyz
      ),
      exposure = trt
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(conditionMessage(err), "The element `A`", fixed = TRUE)
  expect_false(is.null(err$parent))
  # An object of models that does not exist, without data.
  err <- tryCatch(
    table_regression_outcomes(
      outcomes = spicy_no_such_list_xyz,
      exposure = trt
    ),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  expect_match(
    conditionMessage(err$parent),
    "spicy_no_such_list_xyz",
    fixed = TRUE
  )
})

test_that("a missing exposure is refused in both forms", {
  skip_on_cran()
  d <- .of_data()
  m <- list(
    A = stats::lm(sbp ~ trt + age, d),
    B = stats::lm(sbp ~ trt, d)
  )
  expect_error(
    table_regression_outcomes(outcomes = m),
    "`exposure` is required.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(d, outcomes = c(sbp, age)),
    "`exposure` is required.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("a nonlinear model and a class without a table are refused by class", {
  skip_on_cran()
  d <- .of_data()
  m1 <- stats::lm(sbp ~ trt + age, d)
  nl <- stats::nls(
    sbp ~ a + b * age,
    data = d,
    start = list(a = 100, b = 0.5)
  )
  expect_error(
    table_regression_outcomes(outcomes = list(A = m1, B = nl), exposure = age),
    "its rows are its parameters, not terms",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = m1, B = stats::t.test(1:10)),
      exposure = trt
    ),
    "The model for `B` is of class `htest`",
    fixed = TRUE,
    class = "spicy_unsupported"
  )
})

test_that("model_labels is refused in both forms", {
  skip_on_cran()
  d <- .of_data()
  m <- list(
    A = stats::lm(sbp ~ trt + age, d),
    B = stats::lm(sbp ~ trt, d)
  )
  for (ml in list("X", c("x", "y"))) {
    expect_error(
      table_regression_outcomes(
        outcomes = m,
        exposure = trt,
        model_labels = ml
      ),
      "`model_labels` does not apply to `table_regression_outcomes()`.",
      fixed = TRUE,
      class = "spicy_invalid_input"
    )
  }
  expect_error(
    table_regression_outcomes(
      d,
      outcomes = c(sbp, age),
      exposure = trt,
      model_labels = "X"
    ),
    "name them in `outcomes`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("the refusals say what to do with a list of fitted models", {
  skip_on_cran()
  d <- .of_data()
  m1 <- stats::lm(sbp ~ trt + age, d)
  m2 <- stats::lm(sbp ~ trt, d)
  expect_error(
    table_regression_outcomes(outcomes = c(A = m1, B = m2), exposure = trt),
    "joined by `c()`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = m1, B = m2),
      exposure = trt,
      show_columns = c("b", "ame")
    ),
    "Pass each model to `table_regression()` for its AME.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  expect_error(
    table_regression_outcomes(
      outcomes = list(A = m1, B = m2),
      exposure = trt,
      robust = TRUE
    ),
    "Unknown argument of `table_regression_outcomes()`: `robust`.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  # A bare name is the exposure itself; the refusal says how to inject a
  # string an object of that name holds.
  e <- "trt"
  expect_error(
    table_regression_outcomes(outcomes = list(A = m1, B = m2), exposure = e),
    "`e` holds \"trt\": write `exposure = !!e`",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
  td <- broom::tidy(table_regression_outcomes(
    outcomes = list(A = m1, B = m2),
    exposure = !!e
  ))
  expect_identical(td$term, c("trtDrug", "trtDrug"))
})

test_that("an exposure in the zero part only says where it is", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- .class_fixture_data()
  zi <- pscl::zeroinfl(zcnt ~ z | x, data = d)
  expect_error(
    table_regression_outcomes(
      outcomes = list(a = zi, b = stats::glm(cnt ~ x, poisson, d)),
      exposure = x
    ),
    "in the zero part of the model for `a` only",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("the note names strata, smooths and interactions as the model has them", {
  skip_on_cran()
  skip_if_not_installed("survival")
  skip_if_not_installed("mgcv")
  d <- .of_data()
  d$dose <- stats::rnorm(nrow(d))
  m <- list(
    Event = survival::coxph(
      survival::Surv(time, event) ~ trt + age + survival::strata(sex),
      d
    ),
    Strata = survival::coxph(
      survival::Surv(time, event) ~ trt + survival::strata(sex),
      d
    ),
    Frailty = survival::coxph(
      survival::Surv(time, event) ~ trt + age + survival::frailty(site),
      d
    ),
    Smooth = mgcv::gam(sbp ~ trt + s(age) + s(dose), data = d),
    Inter = stats::lm(sbp ~ trt + sex * dose, d),
    Spline = stats::lm(sbp ~ trt + splines::ns(age, 3), d)
  )
  note <- attr(
    suppressWarnings(table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      labels = c(sex = "Sex", dose = "Dose")
    )),
    "note",
    exact = TRUE
  )
  expect_match(
    note,
    "Event: adjusted for age; stratified by Sex.",
    fixed = TRUE
  )
  expect_match(note, "Strata: stratified by Sex.", fixed = TRUE)
  expect_match(note, "Frailty: random effects: site.", fixed = TRUE)
  expect_match(note, "Smooth: adjusted for s(age) and s(dose)", fixed = TRUE)
  expect_match(
    note,
    "Inter: adjusted for Sex, Dose, and Sex \u00D7 Dose.",
    fixed = TRUE
  )
  expect_match(note, "Spline: adjusted for splines::ns(age, 3).", fixed = TRUE)
  expect_no_match(note, "strata(", fixed = TRUE)
  withr::local_options(spicy.language = "fr")
  note <- attr(
    table_regression_outcomes(outcomes = m[1:2], exposure = trt),
    "note",
    exact = TRUE
  )
  expect_match(
    note,
    "Event\u00A0: ajust\u00E9 sur age, stratifi\u00E9 selon sex.",
    fixed = TRUE
  )
})

test_that("the note reads an interaction off the terms of the model", {
  skip_on_cran()
  d <- .of_data()
  d$dose <- stats::rnorm(nrow(d))
  d[["a:b"]] <- stats::rnorm(nrow(d))
  m <- list(
    Fac = stats::lm(sbp ~ trt + factor(sex):dose, d),
    Alone = stats::lm(sbp ~ trt + `a:b`, d),
    Ticked = stats::lm(sbp ~ trt + `a:b`:dose, d),
    Triple = stats::lm(sbp ~ trt + sex:dose:age, d)
  )
  note <- attr(
    table_regression_outcomes(
      outcomes = m,
      exposure = trt,
      labels = c(dose = "Dose (mg)", `a:b` = "AB")
    ),
    "note",
    exact = TRUE
  )
  # A call among the variables of an interaction does not hide it.
  expect_match(
    note,
    "Fac: adjusted for factor(sex) \u00D7 Dose (mg).",
    fixed = TRUE
  )
  # A variable whose name holds a colon is one variable, alone or in an
  # interaction; each part carries its label.
  expect_match(note, "Alone: adjusted for AB.", fixed = TRUE)
  expect_match(note, "Ticked: adjusted for AB \u00D7 Dose (mg).", fixed = TRUE)
  expect_match(
    note,
    "Triple: adjusted for sex \u00D7 Dose (mg) \u00D7 age.",
    fixed = TRUE
  )
  # A terms object without `order` or `factors`: the calls to `:`.
  inter <- .outcomes_interactions(
    NULL,
    c("`a:b`", "`a:b`:c", "x:y:z", "log(x)", "factor(s):d")
  )
  expect_identical(
    inter,
    list(
      `a:b:c` = c("a:b", "c"),
      `x:y:z` = c("x", "y", "z"),
      `factor(s):d` = c("factor(s)", "d")
    )
  )
})

test_that("a stack of tables of outcomes says a shared sentence once", {
  skip_on_cran()
  d <- .of_data()
  crude <- list(
    SBP = stats::lm(sbp ~ trt, d),
    Death = stats::glm(death ~ trt, binomial, d)
  )
  adjusted <- list(
    SBP = stats::lm(sbp ~ trt + age, d),
    Death = stats::glm(death ~ trt + age, binomial, d)
  )
  for (lang in c("en", "fr")) {
    withr::local_options(spicy.language = lang)
    a <- table_regression_outcomes(outcomes = crude, exposure = trt)
    b <- table_regression_outcomes(outcomes = adjusted, exposure = trt)
    # The note of one table is composed of its parts, byte for byte.
    for (t in list(a, b)) {
      expect_identical(
        .compose_note_parts(attr(t, "spicy_note_parts", exact = TRUE)),
        attr(t, "note", exact = TRUE)
      )
    }
    note <- attr(table_stack(Crude = a, Adjusted = b), "note", exact = TRUE)
    separate <- spicy_str("note_outcomes_separate")
    expect_identical(
      lengths(regmatches(note, gregexpr(separate, note, fixed = TRUE))),
      1L
    )
    # The sentence of one panel goes on its line, under its label.
    expect_match(
      note,
      paste0(
        "\n",
        spicy_fmt(
          "note_model_line",
          "Adjusted",
          lowercase_first(spicy_fmt("note_outcomes_adjusted_for", "age"))
        )
      ),
      fixed = TRUE
    )
  }
  expect_match(note, "\nAdjusted\u00A0: ajust\u00E9 sur age.", fixed = TRUE)
})

test_that("the sentence of the one GEE of a mixed list names its outcome", {
  skip_on_cran()
  skip_if_not_installed("geepack")
  d <- .of_data()
  d <- d[order(d$site), ]
  m <- list(
    G = geepack::geeglm(
      death ~ trt + age,
      id = site,
      family = stats::binomial(),
      data = d,
      corstr = "exchangeable"
    ),
    B = stats::glm(death ~ trt + age, binomial, d)
  )
  note <- attr(
    table_regression_outcomes(outcomes = m, exposure = trt),
    "note",
    exact = TRUE
  )
  expect_match(note, "G: GEE working correlation: exchangeable", fixed = TRUE)
  # One GEE alone keeps its sentence bare.
  expect_match(
    attr(table_regression(m$G), "note", exact = TRUE),
    "GEE working correlation: exchangeable",
    fixed = TRUE
  )
})

test_that("partial_p is the Kenward-Roger F of each lmer model", {
  skip_on_cran()
  skip_if_not_installed("lme4")
  skip_if_not_installed("pbkrtest")
  d <- .of_data()
  d$site <- factor(rep(1:30, length.out = nrow(d)))
  models <- list(
    sbp = lme4::lmer(sbp ~ arm3 + age + (1 | site), d),
    w = lme4::lmer(w ~ arm3 + age + (1 | site), d)
  )
  ref <- vapply(
    models,
    function(m) {
      pbkrtest::KRmodcomp(m, diag(4L)[2:3, ])$test["Ftest", "p.value"]
    },
    numeric(1)
  )
  df <- table_regression_outcomes(
    outcomes = models,
    exposure = arm3,
    vcov = "kenward-roger",
    show_columns = c("b", "partial_f", "partial_chi2", "partial_p"),
    p_adjust = "none",
    output = "data.frame"
  )
  p <- df[["p (F)"]]
  expect_equal(p[!is.na(p)], unname(ref), tolerance = 1e-6)
})

test_that("a model has the standard errors of its own table in any unit", {
  skip_on_cran()
  skip_if_not_installed("betareg", "3.2-0")
  skip_if_not_installed("statmod")
  skip_if_not_installed("glmmTMB")
  d <- .class_fixture_data()
  d$prop <- pmin(pmax(2 * d$prop - 0.5, 0), 1)
  d$site <- factor(rep_len(1:10, nrow(d)))
  models <- list(
    betareg = function(d) betareg::betareg(prop ~ v, data = d, quad = 5),
    glmmTMB = function(d) {
      suppressWarnings(glmmTMB::glmmTMB(
        cnt ~ v + (1 | site),
        data = d,
        family = stats::poisson()
      ))
    }
  )
  # In the large unit, the variance betareg and glmmTMB leave is wrong or
  # missing: it is taken by steps that are too long for such a predictor. The
  # search of betareg stops off its maximum there, and the variance of the
  # sites is 0: warnings of both tables.
  large <- c(betareg = 1e3, glmmTMB = 1e7)
  of_fit <- "Model convergence problem|Singular fit"
  for (nm in names(models)) {
    for (u in c(1, large[[nm]])) {
      d$v <- u * (5 + d$x)
      m <- models[[nm]](d)
      said <- capture_warnings(ref <- .of_rows(m, "v"))
      expect_identical(nrow(ref), 1L)
      V <- stats::vcov(m)
      engine <- sqrt((if (nm == "glmmTMB") V$cond else V)["v", "v"])
      expect_identical(
        isTRUE(abs(engine / ref$std.error - 1) < 0.1),
        u == 1,
        info = paste(nm, u)
      )
      out <- NULL
      said <- c(
        said,
        capture_warnings(
          out <- table_regression_outcomes(
            outcomes = list(a = m, b = m),
            exposure = v,
            p_adjust = "none"
          )
        )
      )
      expect_true(all(grepl(of_fit, said)), info = paste(nm, u))
      td <- broom::tidy(out)
      td <- td[td$estimate_type == "B" & td$term == "v", ]
      expect_identical(nrow(td), 2L)
      for (col in c("estimate", "std.error", "conf.low", "conf.high")) {
        gap <- td[[col]] / ref[[col]] - 1
        expect_lt(max(abs(gap)), 1e-10, label = paste(nm, u, col))
      }
    }
  }
})
