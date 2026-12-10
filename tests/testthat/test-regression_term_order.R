# An interaction is a term of order 2 or more (attr(terms, "order")),
# never a label holding a colon: a namespaced call (`splines::ns(x, 3)`),
# a non-syntactic name (`` `a:b` ``) and a level ("Part: 50%") all hold one.

.to_data <- function() {
  set.seed(1)
  n <- 120
  d <- data.frame(
    x = stats::runif(n, 0, 10),
    g = factor(sample(c("a", "b"), n, TRUE))
  )
  d$emp <- factor(
    sample(c("Full", "Part: 50%", "Part: <50%"), n, TRUE),
    levels = c("Full", "Part: 50%", "Part: <50%")
  )
  d[["a:b"]] <- factor(sample(c("u", "w"), n, TRUE))
  d$y <- sin(d$x) + stats::rnorm(n)
  d
}

test_that("a namespaced matrix term is a block, as the bare one is", {
  skip_on_cran()
  skip_if_not_installed("splines")
  d <- .to_data()
  for (f in list(
    y ~ splines::ns(x, 3) + g,
    y ~ stats::poly(x, 2) + g
  )) {
    fit <- stats::lm(f, data = d)
    tl <- attr(stats::terms(fit), "term.labels")[[1L]]
    expect_true(grepl("::", tl, fixed = TRUE))
    k <- sum(startsWith(names(stats::coef(fit)), tl))
    expect_gte(k, 2L)
    out <- trimws(table_regression(fit)$Variable)
    at <- match(paste0(tl, ":"), out)
    expect_false(is.na(at), label = tl)
    expect_identical(out[at + seq_len(k)], as.character(seq_len(k)))
  }
})

test_that("a variable whose name holds a colon is grouped as a factor", {
  skip_on_cran()
  fit <- stats::lm(y ~ `a:b` + x, data = .to_data())
  expect_true("`a:b`w" %in% names(stats::coef(fit)))
  out <- trimws(table_regression(fit)$Variable)
  expect_identical(out[2:4], c("a:b:", "u (ref.)", "w"))
})

test_that("the rows of an interaction term are found when a level holds a colon", {
  skip_on_cran()
  d <- .to_data()
  fit <- stats::lm(y ~ x * emp, data = d)
  rows <- c("x:empPart: 50%", "x:empPart: <50%")
  expect_true(all(rows %in% names(stats::coef(fit))))
  expect_identical(.reg_interaction_rows(list(fit), "x:emp")[["x:emp"]], rows)
  # Flat, the term label labels none of them, and the warning names them.
  w <- expect_warning(
    table_regression(
      fit,
      labels = c("x:emp" = "X by emp"),
      factor_layout = "flat"
    ),
    class = "spicy_unknown_name"
  )
  expect_match(
    conditionMessage(w),
    '"x:emp" names "x:empPart: 50%", "x:empPart: <50%".',
    fixed = TRUE
  )
  # A namespaced term is no interaction, and its rows are no interaction's.
  fit <- stats::lm(y ~ splines::ns(x, 2) * g, data = d)
  expect_identical(
    .reg_interaction_rows(list(fit), "splines::ns(x, 2)"),
    list()
  )
  expect_identical(
    .reg_interaction_rows(list(fit), "splines::ns(x, 2):g")[[1L]],
    c("splines::ns(x, 2)1:gb", "splines::ns(x, 2)2:gb")
  )
})
