# The columns of a sum or Helmert coding are named 1, 2, ...: the levels of
# a factor coded 0, 1, 2. Those rows are no differences with the level 0.

cn_data <- function(n = 150) {
  withr::local_seed(23)
  d <- data.frame(
    k = rep(0:2, length.out = n),
    age = stats::runif(n, 20, 80),
    id = factor(rep(1:10, each = n / 10))
  )
  eta <- c(0, 0.8, 1.5)[d$k + 1] + d$age / 60
  d$g <- factor(d$k)
  d$y <- eta + stats::rnorm(n) + seq(-1, 1, length.out = 10)[d$id]
  d$b <- stats::rbinom(n, 1, stats::plogis(eta - 1.5))
  d$time <- stats::rexp(n, exp(eta - 1))
  d$ev <- stats::rbinom(n, 1, 0.8)
  d
}

# The rows of `g`, and the text of the warnings about its contrasts.
cn_rows <- function(fit, columns = "b", ...) {
  said <- character()
  x <- withCallingHandlers(
    as.data.frame(table_regression(
      fit,
      show_columns = columns,
      output = "long",
      ...
    )),
    spicy_caveat = function(w) {
      if (grepl("are contrasts", conditionMessage(w))) {
        said <<- c(said, conditionMessage(w))
        invokeRestart("muffleWarning")
      }
    }
  )
  x <- x[x$factor_term %in% c("g", "`my g`"), ]
  x$role <- ifelse(x$is_reference, "reference", "estimate")
  list(rows = x, said = said)
}

test_that("a sum-coded factor 0, 1, 2 has no reference among its contrasts", {
  skip_on_cran()
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  d <- cn_data()
  fits <- list(
    stats::lm(y ~ g + age, d),
    stats::glm(b ~ g + age, stats::binomial, d),
    survival::coxph(survival::Surv(time, ev) ~ g + age, d)
  )
  for (fit in fits) {
    got <- cn_rows(fit)
    expect_equal(got$rows$estimate, unname(stats::coef(fit)[c("g1", "g2")]))
    expect_length(got$said, 1L)
    expect_match(
      got$said,
      "The row `1` is the first level against the mean of the levels, the row `2` the second level.",
      fixed = TRUE
    )
    expect_no_match(got$said, "levels themselves")
  }
  # What the warning says of the row 1.
  level <- stats::coef(stats::lm(y ~ 0 + g + age, d))[1:3]
  expect_equal(
    cn_rows(fits[[1]])$rows$estimate,
    unname(level[1:2] - mean(level))
  )
  # The AME are those of the levels, and keep their reference.
  skip_if_not_installed("marginaleffects")
  got <- cn_rows(fits[[1]], c("b", "ame"))
  ame <- got$rows[got$rows$estimate_type == "ame", ]
  expect_equal(ame$factor_level, c("0", "1", "2"))
  expect_equal(ame$estimate, unname(c(NA, level[2:3] - level[1])))
  expect_match(got$said, "The AME compare the levels themselves", fixed = TRUE)
  # A mixed model, coded by its design.
  skip_if_not_installed("lme4")
  fit <- lme4::lmer(y ~ g + age + (1 | id), d)
  got <- cn_rows(fit)
  expect_equal(got$rows$estimate, unname(lme4::fixef(fit)[c("g1", "g2")]))
  expect_length(got$said, 1L)
})

test_that("the codings that name no other level have no warning", {
  skip_on_cran()
  d <- cn_data()
  d$l <- factor(letters[d$k + 1])
  d[["my g"]] <- d$g
  coded <- function(m, names = colnames(m)) {
    dimnames(m) <- list(levels(d$g), names)
    m
  }
  # The levels against the first one, whatever the intercept.
  simple <- coded(stats::contr.treatment(3) - 1 / 3, c("1", "2"))
  got <- cn_rows(stats::lm(y ~ g + age, d, contrasts = list(g = simple)))
  expect_length(got$said, 0L)
  expect_equal(got$rows$role, c("reference", "estimate", "estimate"))
  expect_equal(got$rows$factor_level, c("0", "1", "2"))
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  expect_no_warning(table_regression(stats::lm(y ~ l + age, d)))
  expect_no_warning(table_regression(stats::lm(y ~ 0 + g + age, d)))
  # A matrix of the user has no name; a spaced name is found.
  own <- coded(cbind(c(-1, 0.5, 0.5), c(0, -1, 1)), c("1", "2"))
  got <- cn_rows(stats::lm(y ~ g + age, d, contrasts = list(g = own)))
  expect_match(got$said, "`g` are contrasts, and their names", fixed = TRUE)
  expect_match(got$said, "the first column of the contrast matrix")
  got <- cn_rows(stats::lm(y ~ `my g` + age, d))
  expect_match(got$said, "`my g` are contrasts of `contr.sum`", fixed = TRUE)
  expect_equal(nrow(got$rows), 2L)
})

test_that("the rows of a sum-coded rms fit are those of its lm or glm", {
  skip_on_cran()
  skip_if_not_installed("rms")
  skip_if_not_installed("marginaleffects")
  d <- cn_data()
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  ols <- rms::ols(y ~ g + age, d, x = TRUE, y = TRUE)
  lrm <- rms::lrm(b ~ g + age, d, x = TRUE, y = TRUE)
  Glm <- rms::Glm(b ~ g + offset(age / 90), family = stats::binomial, data = d)
  catg <- rms::catg
  ols_k <- rms::ols(y ~ catg(k) + age, d)
  twin_lm <- stats::lm(y ~ g + age, d)
  twin_glm <- stats::glm(b ~ g + age, stats::binomial, d)
  twin_Glm <- stats::glm(b ~ g + offset(age / 90), stats::binomial, d)
  # The coding is that of the fit, not of the option in force.
  withr::local_options(contrasts = c("contr.treatment", "contr.poly"))
  for (p in list(
    list(ols, twin_lm),
    list(lrm, twin_glm),
    list(Glm, twin_Glm)
  )) {
    got <- cn_rows(p[[1]])
    want <- cn_rows(p[[2]])
    expect_equal(got$said, want$said)
    expect_length(got$said, 1L)
    expect_equal(got$rows$term, c("g1", "g2"))
    expect_equal(got$rows$estimate, want$rows$estimate, tolerance = 1e-4)
  }
  expect_warning(
    tab <- table_regression(ols_k),
    "The coefficients of `k` are contrasts of `contr.sum`",
    fixed = TRUE,
    class = "spicy_caveat"
  )
  expect_no_match(
    paste(capture.output(tab), collapse = " "),
    "(ref.)",
    fixed = TRUE
  )
  # predict() of ols and lrm go by another coding; a Glm is its glm.
  for (fit in list(ols, lrm)) {
    expect_warning(
      got <- cn_rows(fit, c("b", "ame")),
      "its `predict()` codes `g` by `contr.treatment`",
      fixed = TRUE,
      class = "spicy_fallback"
    )
    expect_false(any(
      got$rows$estimate_type == "ame" & !is.na(got$rows$estimate)
    ))
  }
  ame <- function(fit) {
    x <- cn_rows(fit, c("b", "ame"))$rows
    x$estimate[x$estimate_type == "ame" & !is.na(x$estimate)]
  }
  expect_length(ame(Glm), 2L)
  expect_equal(ame(Glm), ame(twin_Glm), tolerance = 1e-5)
  # Under the default coding, and without the data of the fit.
  fit <- rms::ols(y ~ g + age, d)
  got <- cn_rows(fit)
  expect_length(got$said, 0L)
  expect_equal(got$rows$role, c("reference", "estimate", "estimate"))
  # Data changed since: no design gives the fitted values back.
  d$l <- factor(letters[d$k + 1])
  fit_l <- rms::ols(y ~ l + age, d)
  d$age <- rev(d$age)
  expect_null(.rms_contrast_specs(fit_l))
  d <- d[1:20, ]
  expect_null(.rms_contrast_specs(fit))
})

test_that("a sum-coded cph has the survival differences of its coxph", {
  skip_on_cran()
  skip_if_not_installed("rms")
  d <- cn_data()
  Surv <- survival::Surv
  withr::local_options(contrasts = c("contr.sum", "contr.poly"))
  cph <- rms::cph(Surv(time, ev) ~ g + age, d, x = TRUE, y = TRUE, eps = 1e-8)
  cox <- survival::coxph(Surv(time, ev) ~ g + age, d)
  rows <- function(fit) {
    withr::local_seed(4)
    x <- cn_rows(fit, c("b", "rmst"), tau = 1, boot_n = 4)$rows
    x[x$estimate_type != "B" & !is.na(x$estimate), ]
  }
  for (option in c("contr.sum", "contr.treatment")) {
    withr::local_options(contrasts = c(option, "contr.poly"))
    got <- rows(cph)
    want <- rows(cox)
    expect_equal(want$factor_level, c("1", "2"))
    expect_equal(got$factor_level, want$factor_level)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-5)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3)
  }
})
