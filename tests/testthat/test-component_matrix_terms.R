# The rows of poly(x, 2) or ns(x, 3) in a component of a model (zero part,
# dispersion, precision, scale): named after their term, as the levels of a
# factor are named after it.

cm_data <- function() {
  set.seed(3)
  n <- 400
  d <- data.frame(
    x = rnorm(n),
    w = rnorm(n),
    g = factor(rep(c("a", "b"), n / 2))
  )
  d$count <- rpois(n, exp(0.3 + 0.3 * d$x)) * rbinom(n, 1, 0.7)
  d$share <- plogis(0.3 * d$x + rnorm(n))
  d$y <- d$x + rnorm(n)
  d
}

# The rows below the header `head`, up to the next header.
cm_rows <- function(fit, head, ...) {
  v <- table_regression(fit, ...)$Variable
  at <- match(head, trimws(v))
  expect_false(is.na(at))
  below <- v[seq_along(v) > at]
  trimws(below[cumsum(!startsWith(below, " ")) == 0L])
}

test_that("a term with several columns heads its rows in a zero part", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  skip_if_not_installed("glmmTMB")
  d <- cm_data()
  f <- count ~ x | poly(x, 2) + g
  zi <- pscl::zeroinfl(f, data = d)
  want <- c(
    "(Intercept)",
    "poly(x, 2): 1",
    "poly(x, 2): 2",
    "g: a (ref.)",
    "g: b"
  )
  expect_identical(cm_rows(zi, "Zero-inflation:"), want)
  tmb <- glmmTMB::glmmTMB(
    count ~ x,
    ziformula = ~ poly(x, 2) + g,
    data = d,
    family = stats::poisson
  )
  expect_identical(cm_rows(tmb, "Zero-inflation:"), want)
  # The label of the variable, of the term, of a coefficient.
  rows <- function(...) cm_rows(zi, "Zero-inflation:", labels = c(...))[2:3]
  expect_identical(rows(x = "Dose"), c("Dose: 1", "Dose: 2"))
  expect_identical(
    rows(x = "Dose", "poly(x, 2)" = "Curve"),
    c("Curve: 1", "Curve: 2")
  )
  expect_identical(
    rows(x = "Dose", "poly(x, 2)1" = "Linear"),
    c("Dose: Linear", "Dose: 2")
  )
  # The values are those of the coefficients.
  td <- broom::tidy(table_regression(zi))
  i <- match(paste0("Zero-inflation::poly(x, 2)", 1:2), td$term)
  expect_false(anyNA(i))
  expect_equal(
    td$estimate[i],
    unname(coef(zi, "zero")[paste0("poly(x, 2)", 1:2)]),
    tolerance = 1e-10
  )
})

test_that("a term with several columns heads its rows in other components", {
  skip_on_cran()
  skip_if_not_installed("betareg")
  skip_if_not_installed("glmmTMB")
  skip_if_not_installed("ordinal")
  d <- cm_data()
  expect_identical(
    cm_rows(
      betareg::betareg(share ~ x | splines::ns(x, 3) + w, data = d),
      "Precision:"
    ),
    c("(Intercept)", paste0("splines::ns(x, 3): ", 1:3), "w")
  )
  disp <- glmmTMB::glmmTMB(y ~ x, dispformula = ~ poly(w, 2), data = d)
  expect_identical(
    cm_rows(disp, "Dispersion:", labels = c(w = "Dose")),
    c("(Intercept)", "Dose: 1", "Dose: 2")
  )
  d$ord <- cut(d$y, 3, labels = c("lo", "mid", "hi"), ordered_result = TRUE)
  expect_identical(
    cm_rows(
      ordinal::clm(ord ~ x, scale = ~ poly(w, 2), data = d),
      "Scale effects:"
    ),
    c("poly(w, 2): 1", "poly(w, 2): 2")
  )
  # A basis on two variables has the label of neither.
  expect_identical(
    cm_rows(
      betareg::betareg(share ~ x | poly(x, w, degree = 1), data = d),
      "Precision:",
      labels = c(x = "Dose")
    ),
    c("(Intercept)", paste0("poly(x, w, degree = 1): ", c("1.0", "0.1")))
  )
})

test_that("the rows of one factor stay together in a component of two models", {
  skip_on_cran()
  skip_if_not_installed("pscl")
  d <- cm_data()
  fits <- list(
    pscl::zeroinfl(count ~ x | g, data = d),
    pscl::zeroinfl(count ~ x | w, data = d)
  )
  expect_identical(
    cm_rows(fits, "Zero-inflation:"),
    c("(Intercept)", "g: a (ref.)", "g: b", "w")
  )
})
