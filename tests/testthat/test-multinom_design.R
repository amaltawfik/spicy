# A multinom fit keeps neither its design matrix nor, without `Hess = TRUE`,
# its Hessian: nnet computes the Hessian when summary() or vcov() is
# called, on the data named in the call, read again, and the default
# contrasts. A fit whose data have changed, or made with the `contrasts`
# argument, got standard errors that were not its own, without a word
# (.multinom_design_state(), measured 2026-12-19 with nnet 7.3-21). The
# table is refused, and the remedies give the standard errors of the fit.

.md_housing <- function() {
  h <- MASS::housing
  long <- h[rep(seq_len(nrow(h)), h$Freq), ]
  rownames(long) <- NULL
  long
}

.md_se <- function(fit, ...) {
  cf <- as_regression_frame(fit, ...)$coefs
  cf <- cf[cf$estimate_type == "B" & !(cf$is_ref %in% TRUE), ]
  stats::setNames(cf$std_error, cf$term)
}

# The coefficient frames of two multinom fits: labels identical, estimates
# to 1e-6, inference columns to 1e-3 (two optimizer fits).
.md_expect_same_frame <- function(a, b) {
  for (col in c("term", "estimate_type", "outcome_level")) {
    expect_identical(a[[col]], b[[col]], info = col)
  }
  expect_equal(a$estimate, b$estimate, tolerance = 1e-6)
  for (col in c("std_error", "statistic", "p_value", "ci_lower", "ci_upper")) {
    expect_equal(a[[col]], b[[col]], tolerance = 1e-3, info = col)
  }
}

.md_sim <- function() {
  set.seed(3)
  n <- 300
  d <- data.frame(x = stats::rnorm(n), z = stats::rnorm(n))
  eta <- cbind(0, 0.4 + 0.8 * d$x, -0.3 - 0.5 * d$x + 0.6 * d$z)
  pr <- exp(eta) / rowSums(exp(eta))
  d$y <- factor(
    c("a", "b", "c")[apply(pr, 1L, function(p) sample(3L, 1L, prob = p))]
  )
  d
}


test_that("a multinom fit made with the contrasts argument is refused, and its remedies give the standard errors of the fit", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  long <- .md_housing()
  cs <- list(Infl = "contr.sum", Type = "contr.sum", Cont = "contr.sum")
  fit <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long,
    contrasts = cs,
    trace = FALSE
  )
  err <- tryCatch(table_regression(fit), error = function(e) e)
  expect_s3_class(err, "spicy_unsupported")
  msg <- conditionMessage(err)
  expect_match(
    msg,
    "uses other contrasts than the session default",
    fixed = TRUE
  )
  expect_match(msg, "nnet computes the Hessian", fixed = TRUE)
  expect_match(msg, "contrasts(data$f) <- \"contr.sum\"", fixed = TRUE)
  expect_match(msg, "`Hess = TRUE` keeps its Hessian", fixed = TRUE)
  expect_error(as_regression_frame(fit), class = "spicy_unsupported")

  # First remedy: the contrasts set on the factors of the data.
  long_c <- long
  for (v in names(cs)) {
    stats::contrasts(long_c[[v]]) <- cs[[v]]
  }
  fit_data <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long_c,
    trace = FALSE
  )
  # Second remedy: the Hessian kept at the fit.
  fit_hess <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long,
    contrasts = cs,
    Hess = TRUE,
    trace = FALSE
  )
  se_data <- .md_se(fit_data)
  se_hess <- .md_se(fit_hess)
  # The same optimization and the same Hessian: gap measured 0 (Windows),
  # inference at 1e-3.
  expect_equal(se_hess, se_data, tolerance = 1e-3)

  # The oracle: a factor of two levels coded -1 and 1 has half the
  # standard error of its treatment coding. Two optimizations: relative
  # gap measured 5.8e-7. nnet's summary() of `fit` gives the standard
  # error of the treatment coding, twice too large.
  fit_trt <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long,
    trace = FALSE
  )
  se_trt <- .md_se(fit_trt)
  expect_equal(
    unname(se_data["Medium: Cont1"]),
    unname(se_trt["Medium: ContHigh"]) / 2,
    tolerance = 1e-4
  )
  wrong <- summary(fit)$standard.errors["Medium", "Cont1"]
  if (abs(wrong / se_data[["Medium: Cont1"]] - 1) < 0.5) {
    skip("nnet's summary() now reads the contrasts of the fit.")
  }
  expect_gt(wrong / se_data[["Medium: Cont1"]], 1.9)
})


test_that("contrasts in force at the fit and at the table are not refused, changed since they are", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  skip_if_not_installed("withr")
  long <- .md_housing()
  sum_coding <- list(contrasts = c("contr.sum", "contr.poly"))
  fit <- withr::with_options(
    sum_coding,
    nnet::multinom(Sat ~ Infl + Type + Cont, data = long, trace = FALSE)
  )
  # The default contrasts are back: nnet would rebuild the matrix on them.
  expect_identical(c(spicy:::.multinom_design_state(fit)), "contrasts")
  expect_error(as_regression_frame(fit), class = "spicy_unsupported")
  # In force again, as at the fit: the matrix is that of the fit.
  withr::with_options(sum_coding, {
    expect_identical(c(spicy:::.multinom_design_state(fit)), "ok")
    expect_no_error(as_regression_frame(fit))
  })
})


test_that("a cluster-robust variance needs the design matrix, with or without the Hessian", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  skip_if_not_installed("sandwich", "3.1-2")
  long <- .md_housing()
  long$cl <- rep(seq_len(60), length.out = nrow(long))
  cs <- list(Infl = "contr.sum", Type = "contr.sum", Cont = "contr.sum")
  fit_hess <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long,
    contrasts = cs,
    Hess = TRUE,
    trace = FALSE
  )
  # The classical table reads the Hessian of the fit.
  expect_no_error(table_regression(fit_hess))
  # sandwich builds its scores on the matrix nnet rebuilds.
  err <- tryCatch(
    table_regression(fit_hess, vcov = "CR1", cluster = ~cl),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_unsupported")
  expect_match(
    conditionMessage(err),
    "The robust variance is built on a design matrix",
    fixed = TRUE
  )
  expect_match(conditionMessage(err), "contrasts(data$f) <-", fixed = TRUE)
  expect_no_match(conditionMessage(err), "Hess = TRUE", fixed = TRUE)
  # The contrasts on the data: the matrix is that of the fit.
  long_c <- long
  for (v in names(cs)) {
    stats::contrasts(long_c[[v]]) <- cs[[v]]
  }
  fit_data <- nnet::multinom(
    Sat ~ Infl + Type + Cont,
    data = long_c,
    trace = FALSE
  )
  expect_no_error(table_regression(fit_data, vcov = "CR1", cluster = ~cl))
})


test_that("data changed since the fit are refused, and a fit that keeps its Hessian is read as it is", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- .md_sim()
  fit <- nnet::multinom(y ~ x + z, data = d, trace = FALSE)
  fit_hess <- nnet::multinom(y ~ x + z, data = d, Hess = TRUE, trace = FALSE)
  tb_before <- table_regression(fit)
  before <- as.data.frame(tb_before)
  fr_before <- as_regression_frame(fit)$coefs
  expect_identical(c(spicy:::.multinom_design_state(fit)), "ok")

  # Sorted on a predictor: nnet's standard errors moved by up to 20 %.
  d <- d[order(d$x), ]
  err <- tryCatch(table_regression(fit), error = function(e) e)
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "are not those it was fitted on", fixed = TRUE)
  expect_match(
    msg,
    "probably modified after the model was fitted",
    fixed = TRUE
  )
  expect_match(msg, "formula written outside it", fixed = TRUE)
  expect_match(msg, "`Hess = TRUE` keeps its Hessian", fixed = TRUE)
  expect_error(as_regression_frame(fit), class = "spicy_invalid_input")
  # The fit that keeps its Hessian gives the table of before. Two fits:
  # measured 0 apart (Windows).
  .md_expect_same_frame(as_regression_frame(fit_hess)$coefs, fr_before)
  tb_hess <- table_regression(fit_hess)
  expect_identical(names(as.data.frame(tb_hess)), names(before))
  expect_identical(attr(tb_hess, "note"), attr(tb_before, "note"))

  # Rows dropped, one value moved.
  d <- .md_sim()[1:250, ]
  expect_error(table_regression(fit), class = "spicy_invalid_input")
  d <- .md_sim()
  d$z[7] <- d$z[7] + 1e-3
  expect_error(table_regression(fit), class = "spicy_invalid_input")
  # The data of the fit again: read.
  d <- .md_sim()
  expect_equal(as.data.frame(table_regression(fit)), before)
})


test_that("a fit made in a function with its formula written outside is refused with both causes", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  fit_in_fun <- function(f) {
    dd <- .md_sim()
    nnet::multinom(f, data = dd, trace = FALSE)
  }
  err <- tryCatch(
    table_regression(fit_in_fun(y ~ x + z)),
    error = function(e) e
  )
  expect_s3_class(err, "spicy_invalid_input")
  msg <- conditionMessage(err)
  expect_match(msg, "cannot be read again", fixed = TRUE)
  expect_match(msg, "formula written outside it", fixed = TRUE)
  # The remedy: the formula written in the call of the model function.
  fit_in_fun2 <- function() {
    dd <- .md_sim()
    nnet::multinom(y ~ x + z, data = dd, trace = FALSE)
  }
  d <- .md_sim()
  ref <- nnet::multinom(y ~ x + z, data = d, trace = FALSE)
  # Two fits: measured 0 apart (Windows).
  .md_expect_same_frame(
    as_regression_frame(fit_in_fun2())$coefs,
    as_regression_frame(ref)$coefs
  )
  tb_in <- table_regression(fit_in_fun2())
  tb_ref <- table_regression(ref)
  expect_identical(names(as.data.frame(tb_in)), names(as.data.frame(tb_ref)))
  expect_identical(attr(tb_in, "note"), attr(tb_ref, "note"))
})


test_that("the design check passes the fits nnet reads back as they were fitted", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("MASS")
  h <- MASS::housing
  wide <- stats::reshape(
    h,
    idvar = c("Infl", "Type", "Cont"),
    timevar = "Sat",
    direction = "wide"
  )
  names(wide) <- sub("Freq.", "", names(wide), fixed = TRUE)
  set.seed(5)
  d <- data.frame(
    x = stats::rnorm(200),
    lo = stats::rnorm(200, sd = 0.5),
    g = factor(sample(c("u", "v", "w"), 200, TRUE)),
    w0 = rep(c(1, 0, 2, 1), 50)
  )
  d$y2 <- factor(
    stats::rbinom(200, 1, stats::plogis(0.3 + 0.7 * d$x + d$lo)),
    labels = c("no", "yes")
  )
  d$y3 <- factor(sample(c("a", "b", "c"), 200, replace = TRUE))
  d$om <- cbind(0, d$lo, -d$lo)
  dna <- d
  dna$x[c(3, 17, 40)] <- NA
  dna$y3[c(5, 60)] <- NA
  fits <- list(
    weights = nnet::multinom(
      Sat ~ Infl + Type,
      data = h,
      weights = Freq,
      trace = FALSE
    ),
    counts = nnet::multinom(
      cbind(Low, Medium, High) ~ Infl + Type,
      data = wide,
      trace = FALSE
    ),
    two_levels_offset = nnet::multinom(
      y2 ~ x + offset(lo),
      data = d,
      trace = FALSE
    ),
    matrix_offset = nnet::multinom(
      y3 ~ x + g + offset(om),
      data = d,
      trace = FALSE
    ),
    missing_and_subset = nnet::multinom(
      y3 ~ x + g,
      data = dna,
      subset = lo > -0.5,
      trace = FALSE
    ),
    bases = nnet::multinom(
      y3 ~ poly(x, 2) + splines::ns(lo, 3) + g,
      data = d,
      trace = FALSE
    ),
    zero_weights = nnet::multinom(
      y3 ~ x + g,
      data = d,
      weights = w0,
      trace = FALSE
    ),
    no_intercept = nnet::multinom(y3 ~ 0 + x + g, data = d, trace = FALSE),
    intercept_only = nnet::multinom(y3 ~ 1, data = d, trace = FALSE)
  )
  # Probabilities recomputed against those nnet kept: gaps of 2.2e-16 or
  # less measured, for a tolerance of 1e-6.
  for (nm in names(fits)) {
    expect_identical(
      c(spicy:::.multinom_design_state(fits[[nm]])),
      "ok",
      info = nm
    )
  }
})

# ---- Beside another model --------------------------------------------------

# The first column of a multinom() beside a binary model.
mn_beside <- function(..., ref = levels(sochealth$sex)[1L]) {
  d <- sochealth
  d$edu <- factor(d$education, ordered = FALSE)
  d$smoker <- as.integer(d$smoking == "Yes")
  m <- nnet::multinom(edu ~ sex + age, data = d, trace = FALSE)
  other <- transform(d, sex = stats::relevel(sex, ref))
  g <- stats::glm(smoker ~ sex + age, data = other, family = stats::binomial)
  table_regression(list(m, g), ...)$Variable
}

test_that("the reference of a multinom header names the level alone", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  rows <- mn_beside(reference_style = "annotation")
  expect_true("sex: [ref: Female]" %in% trimws(rows))
  expect_length(grep("ref", rows, fixed = TRUE), 1L)
  expect_true(all(
    c("Upper secondary: Male", "Tertiary: Male", "Male") %in% trimws(rows)
  ))
  # The level has the label of its coefficient.
  rows <- mn_beside(
    reference_style = "annotation",
    labels = c(sexFemale = "Women")
  )
  expect_true("sex: [ref: Women]" %in% trimws(rows))
  # Two references: each cell says its own, the header none.
  rows <- mn_beside(reference_style = "annotation", ref = "Male")
  expect_true("sex:" %in% trimws(rows))
  expect_false(any(grepl("[ref: ", rows, fixed = TRUE)))
})

test_that("a coefficient label reaches the rows of every multinom category", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  labs <- c(sexMale = "Men", sexFemale = "Women")
  rows <- trimws(mn_beside(labels = labs))
  expect_true(all(
    c(
      "Upper secondary: Women (ref.)",
      "Tertiary: Women (ref.)",
      "Upper secondary: Men",
      "Tertiary: Men",
      "Women (ref.)",
      "Men"
    ) %in%
      rows
  ))
  expect_false(any(grepl("Male|Female", rows)))
  flat <- trimws(mn_beside(labels = labs, factor_layout = "flat"))
  expect_true(all(
    c("Upper secondary: Women (ref.)", "Upper secondary: Men") %in% flat
  ))
  # Without a label a flat reference row is named as its other level.
  flat <- trimws(mn_beside(factor_layout = "flat"))
  expect_true(all(
    c("Tertiary: sexFemale (ref.)", "Tertiary: sexMale") %in% flat
  ))
})

test_that("a flat interaction of a multinom category has the labels", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- sochealth
  d$edu <- factor(d$education, ordered = FALSE)
  m <- nnet::multinom(edu ~ age * smoking, data = d, trace = FALSE)
  g <- stats::glm(sex ~ age * smoking, data = d, family = stats::binomial)
  rows <- function(...) {
    trimws(table_regression(list(m, g), factor_layout = "flat", ...)$Variable)
  }
  plain <- rows()
  expect_true(all(
    c("Tertiary: age \u00d7 smokingYes", "age \u00d7 smokingYes") %in% plain
  ))
  flat <- rows(labels = c(age = "Age (y)", smokingYes = "Smokes"))
  expect_true(all(
    c(
      "Upper secondary: Age (y) \u00d7 Smokes",
      "Tertiary: Age (y) \u00d7 Smokes",
      "Age (y) \u00d7 Smokes"
    ) %in%
      flat
  ))
  expect_false(any(grepl("age", flat, fixed = TRUE)))
})

test_that("a flat label keeps the equation of a selection model translated", {
  skip_on_cran()
  skip_if_not_installed("sampleSelection")
  set.seed(9)
  d <- data.frame(x = rnorm(400), z = rnorm(400))
  e <- rnorm(400)
  d$s <- d$x + d$z + e > 0
  d$y <- ifelse(d$s, 1 + d$x + 0.5 * e + rnorm(400), NA)
  one <- sampleSelection::selection(s ~ x + z, y ~ x, data = d)
  two <- sampleSelection::selection(s ~ x, y ~ x + z, data = d)
  withr::local_options(spicy.language = "fr")
  rows <- function(...) {
    tb <- table_regression(list(one, two), factor_layout = "flat", ...)
    trimws(tb$Variable)
  }
  plain <- rows()
  at <- endsWith(plain, " x")
  expect_equal(sum(at), 2L)
  expect_identical(
    rows(labels = c(x = "Revenu"))[at],
    sub("x$", "Revenu", plain[at])
  )
})
