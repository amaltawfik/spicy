# A multinom fit with `summ` 1, 2 or 3 groups the identical rows of its data
# before fitting: summary() of nnet fails on it, and so did the table, in the
# 0.14.1 too ("subscript out of bounds"). It is refused by name, with the
# remedy (.refuse_multinom_summ()).

test_that("a multinom fit with summ is refused, and its remedy works", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  skip_if_not_installed("carData")
  data("Womenlf", package = "carData", envir = environment())
  fit_summ <- function(s) {
    suppressWarnings(nnet::multinom(
      partic ~ hincome + children,
      data = Womenlf,
      trace = FALSE,
      summ = s
    ))
  }
  for (s in 1:3) {
    f <- utils::capture.output(fs <- fit_summ(s))
    expect_error(
      table_regression(fs),
      "`summ` other than 0 is not supported",
      fixed = TRUE,
      class = "spicy_unsupported"
    )
    expect_error(as_regression_frame(fs), class = "spicy_unsupported")
  }
  # A value held in a variable is read in the call.
  s_var <- 2
  utils::capture.output(
    fv <- nnet::multinom(
      partic ~ hincome + children,
      data = Womenlf,
      trace = FALSE,
      summ = s_var
    )
  )
  expect_error(table_regression(fv), "75 rows", class = "spicy_unsupported")
  # A value that can no longer be read: the rows of the fit are fewer than
  # those of its data.
  utils::capture.output(
    fg <- local({
      s_gone <- 2
      fit <- nnet::multinom(
        partic ~ hincome + children,
        data = Womenlf,
        trace = FALSE,
        summ = s_gone
      )
      rm(s_gone)
      fit
    })
  )
  expect_error(table_regression(fg), "75 rows", class = "spicy_unsupported")
  # summ = 0 is the fit on the rows; the remedy, a refit without summ,
  # gives the same estimates (nnet's optimizer: 1e-6).
  f0 <- fit_summ(0)
  expect_s3_class(table_regression(f0), "data.frame")
  f1 <- nnet::multinom(
    partic ~ hincome + children,
    data = Womenlf,
    trace = FALSE
  )
  # 2.1e-11 apart (relative).
  expect_equal(stats::coef(f1), stats::coef(fv), tolerance = 1e-6)
  fr <- as_regression_frame(f1)
  expect_identical(fr$info$fit_stats$nobs, 263L)
})
