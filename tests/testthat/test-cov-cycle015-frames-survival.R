# Coverage of the survival extractors: the location scale of a spline
# model, and the refusals of the RMST / risk-difference columns when the
# data or the clusters of a Cox fit cannot be read back.

test_that("the location of a spline model is a log scale, except on the normal scale", {
  skip_on_cran()
  skip_if_not_installed("flexsurv")
  skip_if_not_installed("survival")
  lung <- survival::lung
  link <- function(scale) {
    fit <- flexsurv::flexsurvspline(
      survival::Surv(time, status) ~ age,
      data = lung,
      k = 1,
      scale = scale
    )
    spicy:::.flexsurv_location_link(fit, "survspline")
  }
  expect_identical(link("hazard"), "log")
  expect_identical(link("odds"), "log")
  expect_identical(link("normal"), "probit")
})

test_that("the RMST columns rethrow the error of a Cox fit whose data are gone", {
  skip_on_cran()
  skip_if_not_installed("survival")
  env <- new.env()
  env$dd_gone <- survival::lung
  env$dd_gone$sex <- factor(env$dd_gone$sex)
  fit <- local(
    survival::coxph(survival::Surv(time, status) ~ age + sex, data = dd_gone),
    envir = env
  )
  rm("dd_gone", envir = env)
  # No `subset`: the error of model.frame() is the user's own, untouched.
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 365, boot_n = 5),
    "dd_gone"
  )
})

test_that("the RMST bootstrap refuses clusters that do not match the rows of the fit", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung$sex <- factor(lung$sex)
  lung <- lung[!is.na(lung$inst), ]
  lung$age[c(3, 7)] <- NA
  # A cluster vector taken from the data before coxph() dropped the rows
  # with a missing age: one value per row of the data, not of the fit.
  cl_vec <- lung$inst
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age + sex,
    data = lung,
    cluster = cl_vec
  )
  expect_error(
    table_regression(fit, show_columns = c("b", "rmst"), tau = 365, boot_n = 5),
    "resample the clusters of the fit, and `cl_vec` has 227 values for the 225 rows of the fit.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})

test_that("the estimand bootstrap refuses a table cluster of the wrong length", {
  skip_on_cran()
  skip_if_not_installed("survival")
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = survival::lung
  )
  expect_error(
    spicy:::.estimand_cluster(fit, survival::lung, "CR0", cluster = 1:3),
    "need one cluster per row of the fit",
    class = "spicy_invalid_input"
  )
  # The right length is taken as it is.
  cl <- seq_len(nrow(survival::lung))
  expect_identical(
    spicy:::.estimand_cluster(fit, survival::lung, "CR0", cluster = cl),
    cl
  )
})

test_that("the RMST bootstrap names a cluster vector it cannot read", {
  skip_on_cran()
  skip_if_not_installed("survival")
  lung <- survival::lung
  lung <- lung[!is.na(lung$inst), ]
  cl_vec <- lung$inst
  fit <- survival::coxph(
    survival::Surv(time, status) ~ age,
    data = lung,
    cluster = cl_vec
  )
  # The vector is gone by the time the estimands resample the clusters.
  rm(cl_vec)
  expect_error(
    .estimand_cluster(fit, lung, vcov = NULL, cluster = NULL),
    "`cl_vec` could not be read in its data.",
    fixed = TRUE,
    class = "spicy_invalid_input"
  )
})
