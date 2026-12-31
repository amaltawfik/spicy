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

# predict() of nnet gives the probability of the second category alone, which
# marginaleffects names after the outcome in the data: `yes` for the levels
# "yes" and "no" of `relevel(out, "yes")`. Each outcome is computed in the
# formula, then put in the data; the sign is that of the glm of its category.
test_that("the AME of an outcome computed in the formula are of its category", {
  skip_on_cran()
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("nnet")
  d <- two_data()
  d$z <- d$x + d$num + rep(c(-0.4, 0.1, 0.5), 100L)
  fit_outcome <- function(outcome) {
    do.call(
      nnet::multinom,
      list(
        stats::as.formula(call("~", outcome, quote(x + g))),
        quote(d),
        trace = FALSE,
        reltol = 1e-12,
        maxit = 500
      )
    )
  }
  rows <- function(fit) {
    out <- as.data.frame(
      table_regression(fit, show_columns = c("b", "ame"), output = "long")
    )
    out <- out[out$estimate_type == "ame" & !out$is_reference %in% TRUE, ]
    out[c("term", "outcome_level", "estimate", "std.error")]
  }
  for (outcome in list(
    quote(relevel(out, "yes")),
    # forcats::fct_rev(out).
    quote(factor(out, levels = rev(levels(out)))),
    quote(factor(num, levels = c(1, 0))),
    quote(factor(num, labels = c("no", "yes"))),
    quote(num == 1),
    quote(cut(z, c(-Inf, 0, Inf))),
    quote(z > 0)
  )) {
    info <- deparse1(outcome)
    d$y <- as.factor(eval(outcome, d))
    second <- levels(d$y)[2L]
    d$second <- as.integer(d$y == second)
    fit <- fit_outcome(outcome)
    got <- rows(fit)
    expect_equal(got, rows(fit_outcome(quote(y))), tolerance = 1e-8)
    want <- rows(glm(second ~ x + g, binomial, d))
    expect_equal(got$term, paste0(second, ": ", want$term), info = info)
    expect_equal(got$outcome_level, rep(second, nrow(want)), info = info)
    expect_equal(sign(got$estimate), sign(want$estimate), info = info)
    expect_equal(got$estimate, want$estimate, tolerance = 1e-4, info = info)
    expect_equal(got$std.error, want$std.error, tolerance = 1e-3, info = info)
    tab <- table_regression(fit, show_columns = c("b", "ame"), digits = 4L)
    expect_named(
      tab,
      c("Variable", paste0(second, c(": B", ": AME"))),
      info = info
    )
    expect_equal(
      as.numeric(tab[[3L]][trimws(tab$Variable) == "x"]),
      want$estimate[want$term == "x"],
      tolerance = 1e-3,
      info = info
    )
  }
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
