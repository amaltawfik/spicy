# A multinomial model of an outcome with two categories is a logistic
# regression: its table has the rows of the glm, a factor under its title with
# its reference. nnet holds its coefficients in a vector, not in a matrix.

two_data <- function() {
  withr::local_seed(8)
  n <- 300L
  d <- data.frame(
    x = stats::rnorm(n),
    g = factor(rep(c("a", "b", "c"), length.out = n)),
    old = rep(c(TRUE, FALSE, FALSE, TRUE, FALSE), length.out = n)
  )
  eta <- 0.6 * d$x + 0.7 * (d$g == "b") - 0.3 * d$old
  d$num <- as.integer(eta + stats::rlogis(n) > 0)
  d$out <- factor(d$num, labels = c("no", "yes"))
  d$chr <- as.character(d$out)
  d$log <- d$num == 1
  d
}

two_rows <- function(fit) {
  rows <- as.data.frame(
    table_regression(fit, show_columns = c("b", "ame"), output = "long")
  )
  # Those of the second category, named after it.
  if (!is.null(rows$outcome_level)) {
    rows <- rows[!rows$outcome_level %in% c("no", "0", "FALSE"), ]
    rows$term <- sub("^(yes|1|TRUE): ", "", rows$term)
    rows$factor_level <- sub("^(yes|1|TRUE): ", "", rows$factor_level)
    # A number is the block of its categories.
    rows$factor_term[rows$factor_term == rows$term] <- NA
  }
  rows$is_reference <- rows$is_reference %in% TRUE
  key <- paste(rows$term, rows$estimate_type, rows$factor_level)
  rows <- rows[order(key), ]
  rows[c("term", "factor_term", "factor_level", "is_reference", "estimate")]
}

expect_logistic_rows <- function(fit, logistic) {
  got <- two_rows(fit)
  want <- two_rows(logistic)
  expect_equal(sum(want$factor_term %in% "g"), 6L)
  same <- setdiff(names(want), "estimate")
  expect_equal(got[same], want[same], ignore_attr = TRUE)
  expect_equal(got$estimate, want$estimate, tolerance = 1e-3)
}

test_that("a multinom of two categories has the rows of the glm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- two_data()
  fit <- function(formula) {
    nnet::multinom(formula, d, trace = FALSE, reltol = 1e-12, maxit = 500)
  }
  logistic <- glm(num ~ x + g + old, binomial, d)
  for (formula in list(
    out ~ x + g + old,
    chr ~ x + g + old,
    log ~ x + g + old,
    num ~ x + g + old
  )) {
    expect_logistic_rows(fit(formula), logistic)
  }
  expect_logistic_rows(fit(out ~ x * g), glm(num ~ x * g, binomial, d))
})

test_that("a mblogit of two categories has the rows of the glm", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("mclogit")
  d <- two_data()
  expect_logistic_rows(
    mclogit::mblogit(out ~ x + g + old, data = d, trace = FALSE),
    glm(num ~ x + g + old, binomial, d)
  )
})

test_that("a factor of a multinom of two categories has its title", {
  skip_on_cran()
  skip_if_not_installed("nnet")
  d <- two_data()
  fit <- nnet::multinom(out ~ x + g + old, d, trace = FALSE)
  logistic <- glm(num ~ x + g + old, binomial, d)
  rows <- function(...) {
    body <- as_structured(table_regression(...))$body
    body <- body[body$.variable %in% c("(Intercept)", "x", "g", "old"), ]
    paste(body$.variable, body$.level)
  }
  expect_true(all(c("g NA", "g a", "old NA") %in% rows(logistic)))
  expect_equal(rows(fit), rows(logistic))
  # Beside the glm, its levels under the same title.
  both <- as_structured(table_regression(list(fit, logistic)))$body
  expect_equal(
    both$.level[both$.variable %in% "g" & !is.na(both$.level)],
    c("yes: a", "yes: b", "yes: c", "a", "b", "c")
  )
})
